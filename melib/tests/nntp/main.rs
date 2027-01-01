//
// meli
//
// Copyright 2027 Manos Pitsidianakis <manos@pitsidianak.is>
//
// This file is part of meli.
//
// meli is free software: you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 3 of the License, or
// (at your option) any later version.
//
// meli is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with meli. If not, see <http://www.gnu.org/licenses/>.
//
// SPDX-License-Identifier: EUPL-1.2 OR GPL-3.0-or-later

#![cfg(feature = "nntp")]

pub mod server {
    use std::{
        collections::VecDeque,
        net::{TcpListener, TcpStream},
        sync::{Arc, Mutex},
    };

    use futures::{
        channel::mpsc::{unbounded, UnboundedReceiver, UnboundedSender},
        executor::block_on,
        future::{self, Either},
        io::{AsyncReadExt as _, AsyncWriteExt as _},
        stream::{FuturesUnordered, StreamExt as _},
        FutureExt as _,
    };
    use melib::{
        backends::prelude::*,
        email::{address::MessageID, parser::BytesExt as _, Mail},
        imap::protocol::ImapLineSplit as _,
        utils::connections::Connection,
    };
    use smol::Async;

    #[derive(Debug)]
    /// Server state with only one mailbox (INBOX).
    pub struct ServerState {
        pub envelopes: IndexMap<MessageID, Mail>,
    }

    #[derive(Debug)]
    pub enum ServerEvent {
        Quit,
    }

    #[derive(Clone, Debug)]
    enum StreamEvent {
        Quit,
    }

    #[derive(Clone)]
    pub struct NntpServerConfig {
        pub hostname: String,
        pub port: u16,
        pub tls_acceptor: Option<native_tls::TlsAcceptor>,
    }

    pub struct NntpServer {
        pub listener: Async<TcpListener>,
        pub command_receiver: UnboundedReceiver<ServerEvent>,
        pub state: Arc<Mutex<ServerState>>,
        pub config: NntpServerConfig,
    }

    impl NntpServer {
        pub fn new(
            listener: Async<TcpListener>,
            command_receiver: UnboundedReceiver<ServerEvent>,

            state: Arc<Mutex<ServerState>>,
        ) -> Self {
            let local_addr = listener.as_ref().local_addr().unwrap();
            let hostname = local_addr.ip().to_string();
            let port = local_addr.port();
            Self {
                listener,
                command_receiver,
                state,
                config: NntpServerConfig {
                    hostname,
                    port,
                    tls_acceptor: None,
                },
            }
        }

        pub fn spawn(
            self,
        ) -> std::thread::JoinHandle<(
            std::net::SocketAddr,
            Arc<Mutex<ServerState>>,
            NntpServerConfig,
        )> {
            struct StreamHandle {
                join_handle: std::thread::JoinHandle<()>,
                sender: UnboundedSender<StreamEvent>,
            }
            std::thread::spawn(move || {
                block_on(async move {
                    let Self {
                        listener,
                        mut command_receiver,
                        state,
                        config,
                    } = self;

                    let local_addr = listener.as_ref().local_addr().unwrap();
                    let mut streams: HashMap<usize, StreamHandle> = HashMap::new();
                    let mut queue = VecDeque::new();
                    #[derive(Debug)]
                    enum FutResult {
                        Event(UnboundedReceiver<ServerEvent>, ServerEvent),
                        NewStream(Async<TcpListener>, Async<TcpStream>),
                    }
                    let mut fut_set: FuturesUnordered<futures::future::BoxFuture<'_, FutResult>> =
                        FuturesUnordered::new();
                    fut_set.push(
                        {
                            async move {
                                let (stream, _) = listener.accept().await.unwrap();
                                FutResult::NewStream(listener, stream)
                            }
                        }
                        .boxed(),
                    );
                    fut_set.push(
                        {
                            async move {
                                let command = command_receiver.next().await.unwrap();
                                FutResult::Event(command_receiver, command)
                            }
                        }
                        .boxed(),
                    );
                    'server_loop: loop {
                        while let Some(server_event) = queue.pop_front() {
                            let quit = matches!(server_event, ServerEvent::Quit);
                            log::debug!("server got {server_event:?}");
                            let event = match server_event {
                                ServerEvent::Quit => StreamEvent::Quit,
                            };
                            for (i, stream) in streams.values_mut().enumerate() {
                                if stream.sender.unbounded_send(event.clone()).is_err() {
                                    log::warn!(
                                        "Did not send event {event:?} to stream {i} because it \
                                         disconnected"
                                    );
                                }
                            }
                            if quit {
                                break 'server_loop;
                            }
                        }
                        if let Some(next) = fut_set.next().await {
                            match next {
                                FutResult::NewStream(listener, tcp_stream) => {
                                    fut_set.push(
                                        {
                                            async move {
                                                let (stream, _) = listener.accept().await.unwrap();
                                                FutResult::NewStream(listener, stream)
                                            }
                                        }
                                        .boxed(),
                                    );
                                    let tcp_stream =
                                        Connection::new_tcp(tcp_stream.into_inner().unwrap());
                                    let tcp_stream = if let Some(acceptor) = &config.tls_acceptor {
                                        // Need to perform TLS handshake which might block.
                                        let tcp_stream = match acceptor.accept(tcp_stream) {
                                            Err(native_tls::HandshakeError::WouldBlock(
                                                midhandshake_stream,
                                            )) => {
                                                let mut midhandshake_stream =
                                                    Some(midhandshake_stream);
                                                loop {
                                                    match midhandshake_stream
                                                        .take()
                                                        .unwrap()
                                                        .handshake()
                                                    {
                                                        Ok(r) => {
                                                            break Ok(r);
                                                        }
                                                        Err(
                                                            native_tls::HandshakeError::WouldBlock(
                                                                stream,
                                                            ),
                                                        ) => {
                                                            midhandshake_stream = Some(stream);
                                                        }
                                                        Err(err) => {
                                                            break Err(Error::from(err).set_kind(ErrorKind::Network(
                                                                        NetworkErrorKind::InvalidTLSConnection,
                                                            )));
                                                        }
                                                    }
                                                }
                                            }
                                            Err(err) => {
                                                Err(Error::from(err).set_kind(ErrorKind::Network(
                                                    NetworkErrorKind::InvalidTLSConnection,
                                                )))
                                            }
                                            Ok(val) => Ok(val),
                                        };
                                        tcp_stream.map(|tcp_stream| {
                                            Async::new(Connection::new_tls(tcp_stream)).unwrap()
                                        })
                                    } else {
                                        Ok(Async::new(tcp_stream).unwrap())
                                    };
                                    match tcp_stream {
                                        Ok(tcp_stream) => {
                                            let idx = streams.len();
                                            let (sender, stream_receiver) = unbounded();
                                            let mut stream = NntpServerStream::new(
                                                tcp_stream,
                                                state.clone(),
                                                stream_receiver,
                                            );
                                            let greet = stream.greet().await;
                                            match greet {
                                                Ok(()) => {
                                                    let join_handle =
                                                        std::thread::spawn(move || {
                                                            block_on(async move {
                                                                while !stream.next().await {}
                                                            });
                                                        });
                                                    streams.insert(
                                                        idx,
                                                        StreamHandle {
                                                            sender,
                                                            join_handle,
                                                        },
                                                    );
                                                }
                                                Err(err) => {
                                                    log::warn!(
                                                        "Could not greet client {idx}: {err}"
                                                    );
                                                }
                                            }
                                        }
                                        Err(err) => {
                                            log::error!(
                                                "Could not perform TLS handshake with client: \
                                                 {err}"
                                            );
                                        }
                                    }
                                }
                                FutResult::Event(mut command_receiver, server_event) => {
                                    queue.push_back(server_event);
                                    fut_set.push(
                                        {
                                            async move {
                                                let command =
                                                    command_receiver.next().await.unwrap();
                                                FutResult::Event(command_receiver, command)
                                            }
                                        }
                                        .boxed(),
                                    );
                                }
                            }
                        }
                    }
                    log::debug!("waiting on {} stream handles", streams.len());
                    for handle in streams.into_values() {
                        handle.join_handle.join().unwrap();
                    }
                    (local_addr, state, config)
                })
            })
        }
    }

    struct NntpServerStream {
        tcp_stream: Async<Connection>,
        state: Arc<Mutex<ServerState>>,
        stream_receiver: UnboundedReceiver<StreamEvent>,
        buf: Vec<u8>,
        buf_start: usize,
        buf_end: usize,
        events: VecDeque<StreamEvent>,
    }

    impl std::fmt::Debug for NntpServerStream {
        fn fmt(&self, fmt: &mut std::fmt::Formatter) -> std::fmt::Result {
            fmt.debug_struct("NntpServerStream")
                .field("tcp_stream", &self.tcp_stream)
                .field("state", &self.state)
                .finish_non_exhaustive()
        }
    }

    impl NntpServerStream {
        fn new(
            tcp_stream: Async<Connection>,
            state: Arc<Mutex<ServerState>>,
            stream_receiver: UnboundedReceiver<StreamEvent>,
        ) -> Self {
            Self {
                tcp_stream,
                state,
                stream_receiver,
                buf: vec![0; 64 * 1024],
                buf_start: 0,
                buf_end: 0,
                events: VecDeque::new(),
            }
        }

        async fn next(&mut self) -> bool {
            async fn read_line<'a>(
                tcp_stream: &mut Async<Connection>,
                buf: &'a mut [u8],
                start: &mut usize,
                end: &mut usize,
            ) -> Result<Option<&'a [u8]>> {
                // log::trace!(
                //     "read_line: buf={:?} start = {start:?} end = {end:?}",
                //     String::from_utf8_lossy(&buf[..*end])
                // );
                if *start == 0 || !buf[*start..*end].contains_subsequence(b"\r\n") {
                    let read_bytes = tcp_stream.read(&mut buf[*end..]).await?;
                    *end += read_bytes;
                    // log::trace!(
                    //     "read_line: read_bytes = {read_bytes:?} buf = {:?}",
                    //     String::from_utf8_lossy(&buf[..*end])
                    // );
                    if !buf[*start..*end].contains_subsequence(b"\r\n") {
                        // log::trace!("read_line: returning None");
                        return Ok(None);
                    }
                    let Some(input) = buf[*start..*end].split_rn().next() else {
                        // log::trace!("read_line: returning None");
                        return Ok(None);
                    };
                    *start += input.len();
                    if *start == *end {
                        *start = 0;
                        *end = 0;
                    }
                    // log::trace!("read_line: returning {:?}", String::from_utf8_lossy(input));
                    Ok(Some(input))
                } else {
                    let rest = &buf[*start..*end];
                    let input = rest.split_rn().next().unwrap();
                    *start += input.len();
                    if *start == *end {
                        *start = 0;
                        *end = 0;
                    }
                    // log::trace!("read_line: returning {:?}", String::from_utf8_lossy(input));
                    Ok(Some(input))
                }
            }
            'outer: loop {
                if let Some(ret) = self.recv().await {
                    return ret;
                }
                let Self {
                    ref mut tcp_stream,
                    state: _,
                    ref mut buf,
                    ref mut events,
                    ref mut stream_receiver,
                    ref mut buf_start,
                    ref mut buf_end,
                } = self;
                let mut read_fut = Box::pin(read_line(tcp_stream, buf, buf_start, buf_end));
                let input = match future::select(&mut read_fut, stream_receiver.next()).await {
                    Either::Left((value1, _)) => {
                        let value1 = match value1 {
                            Ok(v) => v,
                            Err(err) => {
                                log::warn!("Client disconnected: {err}");
                                return true;
                            }
                        };
                        if value1.is_none() {
                            continue 'outer;
                        }
                        drop(read_fut);
                        value1.unwrap()
                    }
                    Either::Right((event, _)) => {
                        drop(read_fut);
                        events.push_back(event.unwrap());
                        continue 'outer;
                    }
                };
                let line = String::from_utf8_lossy(input).to_string();
                log::debug!("loop_handler 'main received: {line:?}");
                let mut logout = false;
                let line = line.strip_suffix("\r\n").unwrap();
                let (cmd, rest) = line.split_once(' ').unwrap_or((line, ""));
                match cmd {
                    "CAPABILITIES" => {
                        assert_eq!(rest, "");
                        // note: we skipped COMPRESS DEFLATE for
                        // implementation simplicity
                        self.tcp_stream
                .write_all(b"101 Capability list:\r\nVERSION 2\r\nREADER\r\nNEWNEWS\r\nLIST ACTIVE ACTIVE.TIMES NEWSGROUPS OVERVIEW.FMT\r\nHDR\r\nOVER\r\n.\r\n").await
                .unwrap();
                        self.tcp_stream.flush().await.unwrap();
                    }
                    "GROUP" => {
                        assert_eq!(rest, "org.nongnu.qemu-devel");
                        self.tcp_stream
                            .write_all(b"211 1285756 1 1285757 org.nongnu.qemu-devel\r\n")
                            .await
                            .unwrap();
                        self.tcp_stream.flush().await.unwrap();
                    }
                    "ARTICLE" => {
                        assert_eq!(rest, "<20240910-rust-pl011-v10-8-85a89ee33c40@linaro.org>");

                        let msg_id = MessageID::new(rest);

                        self.tcp_stream
                            .write_all(b"220 1096305 <20240910-rust-pl011-v10-8-85a89ee33c40@linaro.org> article retrieved - head and body follow\r\n")
                            .await
                            .unwrap();

                        let response = String::from_utf8(
                            self.state.lock().unwrap().envelopes[&msg_id].bytes.clone(),
                        )
                        .unwrap();
                        for line in response.lines() {
                            if line.starts_with('.') {
                                // > If any line of the data block begins with the "termination octet" ("." or %x2E), that line MUST be "dot-stuffed" by prepending an additional termination octet to that line of the block.
                                // Source: "3.1.1.  Multi-line Data Blocks" (RFC 3977)

                                self.tcp_stream.write_all(b".").await.unwrap();
                            }
                            self.tcp_stream.write_all(line.as_bytes()).await.unwrap();
                            self.tcp_stream.write_all(b"\r\n").await.unwrap();
                        }
                        self.tcp_stream.write_all(b".\r\n").await.unwrap();
                        self.tcp_stream.flush().await.unwrap();
                    }
                    "QUIT" => {
                        assert_eq!(rest, "");
                        self.tcp_stream
                            .write_all(b"205 NNTP Service exits normally\r\n")
                            .await
                            .unwrap();
                        self.tcp_stream.flush().await.unwrap();
                        logout = true;
                    }
                    _ => panic!("Unexpected cmd: {cmd:?} {rest:?}"),
                }
                return logout;
            }
        }

        async fn greet(&mut self) -> Result<()> {
            self.tcp_stream
                .write_all(b"201 nntp.lore.kernel.org ready - post via email\r\n")
                .await
                .unwrap();
            self.tcp_stream.flush().await.unwrap();
            Ok(())
        }

        async fn recv(&mut self) -> Option<bool> {
            let Self {
                ref mut tcp_stream,
                ref mut events,
                ref mut stream_receiver,
                ..
            } = self;
            while let Ok(event) = stream_receiver.try_recv() {
                events.push_back(event);
            }
            let any = !events.is_empty();
            #[expect(
                clippy::never_loop,
                reason = "we might add new StreamEvent variants in the future"
            )]
            while let Some(event) = events.pop_front() {
                match event {
                    StreamEvent::Quit => {
                        // We ignore I/O errors because client might have already exited
                        log::debug!("main loop_handler received StreamEvent::Quit");
                        _ = tcp_stream.write_all(b"* BYE cruel world\r\n").await;
                        _ = tcp_stream.flush().await;
                        return Some(true);
                    }
                }
            }
            if any {
                Some(false)
            } else {
                None
            }
        }
    }
}

mod tests {
    use std::{
        net::TcpListener,
        sync::{Arc, Mutex},
    };

    use futures::{
        channel::mpsc::{unbounded, UnboundedSender},
        executor::block_on,
    };
    use melib::{
        email::{address::MessageID, Mail},
        utils::{
            logging::{LogLevel, Logger},
            patch_retrieve::{PatchSource as _, PublicInboxNNTP},
        },
    };
    use tempfile::TempDir;

    use super::server::*;

    struct NntpTest {
        _logger: Logger,
        _temp_dir: TempDir,
        server_state: Arc<Mutex<ServerState>>,
        server_sender: UnboundedSender<ServerEvent>,
        nntp_server: NntpServer,
    }

    fn setup() -> NntpTest {
        let _logger = Logger::new_with(LogLevel::TRACE, true);
        let temp_dir = TempDir::new().unwrap();

        for var in [
            "HOME",
            "XDG_CACHE_HOME",
            "XDG_STATE_HOME",
            "XDG_CONFIG_DIRS",
            "XDG_CONFIG_HOME",
            "XDG_DATA_DIRS",
            "XDG_DATA_HOME",
        ] {
            std::env::remove_var(var);
        }
        for (var, dir) in [
            ("HOME", temp_dir.path().to_path_buf()),
            ("XDG_CACHE_HOME", temp_dir.path().join(".cache")),
            ("XDG_STATE_HOME", temp_dir.path().join(".local/state")),
            ("XDG_CONFIG_HOME", temp_dir.path().join(".config")),
            ("XDG_DATA_HOME", temp_dir.path().join(".local/share")),
        ] {
            std::fs::create_dir_all(&dir).unwrap_or_else(|err| {
                panic!("Could not create {} path, {}: {}", var, dir.display(), err);
            });
            std::env::set_var(var, &dir);
        }

        let server_state = Arc::new(Mutex::new(ServerState {
            envelopes: Default::default(),
        }));

        let listener = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let (server_sender, server_receiver) = unbounded();
        let listener = smol::Async::new(listener).unwrap();
        let nntp_server = NntpServer::new(listener, server_receiver, Arc::clone(&server_state));

        NntpTest {
            _logger,
            _temp_dir: temp_dir,
            server_state,
            server_sender,
            nntp_server,
        }
    }
    /// Test that fetching from `nntp.lore.kernel.org` works by faking a connection based on a
    /// pre-recorded session with the actual lore server.
    #[test_fork::test]
    #[ignore = "sets up a local TCP server on a random port"]
    fn test_lore_nntp_fetch() {
        let NntpTest {
            _logger,
            _temp_dir,
            server_state,
            server_sender,
            nntp_server,
        } = setup();
        let response = r#"From: Manos Pitsidianakis <manos.pitsidianakis@linaro.org>
Date: Tue, 10 Sep 2024 15:35:14 +0300
Subject: [PATCH v10 8/9] rust: add utility procedural macro crate
MIME-Version: 1.0
Content-Type: text/plain; charset="utf-8"
Content-Transfer-Encoding: 7bit
Message-Id: <20240910-rust-pl011-v10-8-85a89ee33c40@linaro.org>
References: <20240910-rust-pl011-v10-0-85a89ee33c40@linaro.org>
In-Reply-To: <20240910-rust-pl011-v10-0-85a89ee33c40@linaro.org>
To: qemu-devel@nongnu.org
X-Mailer: b4 0.15-dev-c2c95
X-Developer-Signature: v=1; a=openpgp-sha256; l=16713;
 i=manos.pitsidianakis@linaro.org; h=from:subject:message-id;
 bh=4ZjER4mNdE/IH7uNW5mSaBQ6glGgNblSnk+jHzN8dog=;
 b=LS0tLS1CRUdJTiBQR1AgTUVTU0FHRS0tLS0tCgpvd0VCYlFLUy9aQU5Bd0FLQVhjcHgzQi9mZ
 25RQWNzbVlnQm00RDBNOTFkR2pjQTFVQzRKZC8zZUxQRnhJOTEyCllRRnNJS3VybzlXOUhjQzM4
 ZTZKQWpNRUFBRUtBQjBXSVFUTVhCdE9SS0JXODRkd0hSQjNLY2R3ZjM0SjBBVUMKWnVBOURBQUt
 DUkIzS2Nkd2YzNEowUERGRC85aUJPaytiVWR3MzhDSjJiazk4Ni8vNUxINXlyWHkyRlluN0UxVg
 o5MmRqbE9LTklJVmJyVXZUWFZVQnFWdGV2czhmdmI0VHd1b0o1YkJFUytqSWpRbjR6aEczOGkwQ
 llKQTFvYWZFClR2U3JicXJMY0FTOUJSdDRoK3I0anJSSG1kRlV6elNZQ3lMQXJyclFISFVNYUdH
 ZGVOZzE4bXozMEtWd1FRMTgKaWdrajRDS1NwTWdYVXFQR2F0VVRML3NyOUczWDRBOFhQN0NmK3E
 0a2tOc1hUQUhEajhJTFdUeGFnOEkwQ3hHbgpzamhJYnFTZ3VRSlZOQXBPRVdCQXh3SGREelBZQT
 dCaFZQNHgwcytxRVczUVpVUkhjdW1yR1czdXhpSjhScnhaCjlVWnhDaWFDTmFNUWdHZVVVZG5vZ
 nNVRUkwMHFWWGY4Qmcwa09Hem5YSDRUYXFZTGVQd0h5MGVVdWU0TzVZRlYKaytRVkZ3RlVNcFND
 dk00NHhqdzNlbTVxWW9IUEFmbC9lODdrTE12QUt4OFNpOTRWLzd4WVArYUF4ZEdqMXN5WAo5R2c
 1L1dnYXByZVV4NzViTlZXQ1lJYksydGo0R21ORDJidk1KQ3M0VzJWZ0hsaEduR3hMbmlVU05sa1
 JJYmJwCjhXcS9GT3NOV1VjcmsvT0c3TGt5d0s2aG1CQ3F5L291UE9Wei9LUzZxQjdiN1lZeHROR
 lJOdWk2WlVJWjkwZkIKZTZibkhwNHQ5TGtSTGNYM1NGc1RHd0YrQXd6VTNiRS94NVQ5dnJ6OFB0
 Zjd0bUpISjU5V0VSZU9SUmpVQkl5Lwp3WjhxWjF2SkMwTklHMWpOMlNjSlh2L1ZTK09ydnlZSUF
 RNzN6QnNUTTVodklScGVVVVdGMDFuL2MxaFZpb0JNCm45cTRJZz09Cj1tQitiCi0tLS0tRU5EIF
 BHUCBNRVNTQUdFLS0tLS0K
X-Developer-Key: i=manos.pitsidianakis@linaro.org; a=openpgp;
 fpr=7C721DF9DB3CC7182311C0BF68BC211D47B421E1
X-Spam_score_int: -20
X-Spam_score: -2.1
X-Spam_bar: --
X-Spam_report: (-2.1 / 5.0 requ) BAYES_00=-1.9, DKIM_SIGNED=0.1,
 DKIM_VALID=-0.1, DKIM_VALID_AU=-0.1, DKIM_VALID_EF=-0.1,
 RCVD_IN_DNSWL_NONE=-0.0001, SPF_HELO_NONE=0.001,
 SPF_PASS=-0.001 autolearn=ham autolearn_force=no
X-Spam_action: no action
X-BeenThere: qemu-devel@nongnu.org
X-Mailman-Version: 2.1.29
Precedence: list
List-Id: <qemu-devel.nongnu.org>
List-Unsubscribe: <https://lists.nongnu.org/mailman/options/qemu-devel>,
 <mailto:qemu-devel-request@nongnu.org?subject=unsubscribe>
List-Archive: <https://lists.nongnu.org/archive/html/qemu-devel>
List-Post: <mailto:qemu-devel@nongnu.org>
List-Help: <mailto:qemu-devel-request@nongnu.org?subject=help>
List-Subscribe: <https://lists.nongnu.org/mailman/listinfo/qemu-devel>,
 <mailto:qemu-devel-request@nongnu.org?subject=subscribe>
Errors-To: qemu-devel-bounces+qemu-devel=archiver.kernel.org@nongnu.org
Sender: qemu-devel-bounces+qemu-devel=archiver.kernel.org@nongnu.org
Xref: nntp.lore.kernel.org org.nongnu.qemu-devel:1096305
	org.nongnu.qemu-arm:56900
Newsgroups: org.nongnu.qemu-devel,org.nongnu.qemu-arm
Path: nntp.lore.kernel.org!not-for-mail

This commit adds a helper crate library, qemu-api-macros for derive (and
other procedural) macros to be used along qemu-api.

It needs to be a separate library because in Rust, procedural macros, or
macros that can generate arbitrary code, need to be special separate
compilation units.

Only one macro is introduced in this patch, #[derive(Object)]. It
generates a constructor to register a QOM TypeInfo on init and it must
be used on types that implement qemu_api::definitions::ObjectImpl trait.

Signed-off-by: Manos Pitsidianakis <manos.pitsidianakis@linaro.org>
---
 MAINTAINERS                                        |  1 +
 rust/meson.build                                   |  1 +
 rust/qemu-api-macros/Cargo.lock                    | 47 ++++++++++++++++++++++
 rust/qemu-api-macros/Cargo.toml                    | 25 ++++++++++++
 rust/qemu-api-macros/README.md                     |  1 +
 rust/qemu-api-macros/meson.build                   | 25 ++++++++++++
 rust/qemu-api-macros/src/lib.rs                    | 43 ++++++++++++++++++++
 rust/qemu-api/meson.build                          |  3 ++
 scripts/archive-source.sh                          |  4 +-
 scripts/make-release                               |  3 +-
 subprojects/.gitignore                             |  4 ++
 .../packagefiles/proc-macro2-1-rs/meson.build      | 31 ++++++++++++++
 subprojects/packagefiles/quote-1-rs/meson.build    | 29 +++++++++++++
 subprojects/packagefiles/syn-2-rs/meson.build      | 40 ++++++++++++++++++
 subprojects/proc-macro2-1-rs.wrap                  |  7 ++++
 subprojects/quote-1-rs.wrap                        |  7 ++++
 subprojects/syn-2-rs.wrap                          |  7 ++++
 subprojects/unicode-ident-1-rs.wrap                |  7 ++++
 subprojects/unicode-ident-1-rs/meson.build         | 20 +++++++++
 19 files changed, 303 insertions(+), 2 deletions(-)

[actual diff trimmed]
-- 
2.45.2

"#;
        let mail = Mail::new(response.as_bytes().to_vec(), None).unwrap();
        server_state
            .lock()
            .unwrap()
            .envelopes
            .insert(mail.envelope.message_id.clone(), mail);
        let fut = async move {
            let lore = PublicInboxNNTP {
                server_hostname: nntp_server.config.hostname.clone(),
                port: Some(nntp_server.config.port),
            };
            let msg_id = "20240910-rust-pl011-v10-8-85a89ee33c40@linaro.org";
            let nntp_server_handle = nntp_server.spawn();
            assert_eq!(
                &String::from_utf8(
                    lore.fetch("qemu-devel.nongnu.org", MessageID::new(msg_id))
                        .unwrap()
                        .await
                        .unwrap()
                        .bytes
                )
                .unwrap(),
                &response.replace('\n', "\r\n")
            );
            server_sender.unbounded_send(ServerEvent::Quit).unwrap();
            nntp_server_handle.join().unwrap();
        };
        std::thread::spawn(move || {
            block_on(fut);
        })
        .join()
        .unwrap();
    }
}
