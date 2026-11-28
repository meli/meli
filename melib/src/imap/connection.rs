/*
 * meli - imap module.
 *
 * Copyright 2017 - 2019 Manos Pitsidianakis
 *
 * This file is part of meli.
 *
 * meli is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * meli is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with meli. If not, see <http://www.gnu.org/licenses/>.
 */

use std::{
    borrow::Cow,
    collections::{HashMap, VecDeque},
    convert::TryFrom as _,
    fmt::Write as _,
    future::Future,
    num::{NonZeroU32, NonZeroU64, Saturating},
    pin::Pin,
    sync::Arc,
    time::{Duration, Instant, SystemTime},
};

use base64::{engine::general_purpose::STANDARD as base64, Engine as _};
use futures::{
    io::{AsyncReadExt as _, AsyncWriteExt as _},
    lock::{
        MappedMutexGuard as FutureMappedMutexGuard, Mutex as FutureMutex,
        MutexGuard as FutureMutexGuard,
    },
};
use imap_codec::{
    encode::{Encoder as _, Fragment},
    imap_types, CommandCodec,
};
use imap_types::{
    auth::AuthMechanism,
    command::{Command, CommandBody},
    core::{AString, Atom, Literal, LiteralMode, NString, Tag, Text, Vec1},
    extensions::{compress::CompressionAlgorithm, enable::CapabilityEnable},
    flag::Flag as ImapCodecFlag,
    mailbox::Mailbox,
    response::{Capability, Code, StatusBody, StatusKind},
    search::SearchKey,
    secret::Secret,
    sequence::SequenceSet,
    status::{StatusDataItem, StatusDataItemName},
    IntoStatic,
};
use native_tls::TlsConnector;
use smol::Async;

use crate::{
    backends::{
        prelude::{EnvelopeHash, Flag, Query},
        BackendEvent, BackendMailbox as _, MailboxHash, RefreshEvent, RefreshEventKind,
        SpecialUsageMailbox,
    },
    email::parser::BytesExt as _,
    error::*,
    imap::{
        email::generate_envelope_hash,
        protocol::{id_ext::id_ext_response, ImapLineSplit as _, SelectResponse},
        search::ToImapSearch as _,
        sync::cache::ImapCache as _,
        ImapMailbox, ImapServerConf, UIDStore, UID,
    },
    text::Truncate as _,
    utils::{
        connections::{std_net::connect as tcp_stream_connect, Connection},
        futures::timeout as timeout_fn,
    },
    LogLevel,
};

const IMAP_PROTOCOL_TIMEOUT: Duration = Duration::from_secs(60 * 28);

macro_rules! imap_log {
    ($fn:ident, $conn:expr, $fmt:literal, $($t:tt)*) => {
        log::$fn!(std::concat!("{} ", $fmt), $conn.id, $($t)*);
    };
    ($fn:ident, $conn:expr, $fmt:literal) => {
        log::$fn!(std::concat!("{} ", $fmt), $conn.id);
    };
}

#[derive(Clone, Copy, Debug)]
pub enum ImapProtocol {
    IMAP { extension_use: ImapExtensionUse },
    ManageSieve,
}

impl Default for ImapProtocol {
    fn default() -> Self {
        Self::IMAP {
            extension_use: ImapExtensionUse::default(),
        }
    }
}

impl ImapProtocol {
    /// If `self` variant supports the `DEFLATE` extension, set a new value for
    /// whether it will be used or not, otherwise silently ignore the new
    /// value.
    pub fn set_deflate(&mut self, value: bool) {
        match self {
            Self::ManageSieve => {}
            Self::IMAP {
                extension_use:
                    ImapExtensionUse {
                        ref mut deflate, ..
                    },
            } => {
                *deflate = value;
            }
        }
    }
}

#[derive(Clone, Copy, Debug)]
#[non_exhaustive]
pub struct ImapExtensionUse {
    pub auth_anonymous: bool,
    pub condstore: bool,
    pub idle: bool,
    pub deflate: bool,
    pub oauth2: bool,
    pub id: bool,
}

impl Default for ImapExtensionUse {
    fn default() -> Self {
        Self {
            auth_anonymous: false,
            condstore: true,
            idle: true,
            deflate: true,
            oauth2: false,
            id: false,
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum MailboxSelection {
    None,
    Select {
        mailbox_hash: MailboxHash,
        latest_response: SelectResponse,
        finished: bool,
    },
    Examine {
        mailbox_hash: MailboxHash,
        latest_response: SelectResponse,
        finished: bool,
    },
}

impl MailboxSelection {
    pub fn take(&mut self) -> Self {
        std::mem::replace(self, Self::None)
    }

    pub fn is(&self, needle: &MailboxHash) -> &Self {
        match self {
            Self::None => self,
            Self::Examine { mailbox_hash, .. } | Self::Select { mailbox_hash, .. }
                if mailbox_hash == needle =>
            {
                self
            }
            _ => &Self::None,
        }
    }

    pub fn mailbox_hash(&self) -> Option<&MailboxHash> {
        match self {
            Self::None => None,
            Self::Examine { mailbox_hash, .. } | Self::Select { mailbox_hash, .. } => {
                Some(mailbox_hash)
            }
        }
    }
}

const POOL_LIMIT: usize = 5;

#[derive(Debug)]
pub struct ConnectionMutex {
    pub inner: FutureMutex<ImapConnection>,
    pub pool: [FutureMutex<Option<ImapConnection>>; POOL_LIMIT],
    pub server_conf: ImapServerConf,
    pub uid_store: Arc<UIDStore>,
    pub use_connection_pool: bool,
}

#[derive(Debug)]
pub enum ConnectionMutexGuard<'a> {
    Main(FutureMutexGuard<'a, ImapConnection>),
    Pool(FutureMappedMutexGuard<'a, Option<ImapConnection>, ImapConnection>),
}

impl std::ops::Deref for ConnectionMutexGuard<'_> {
    type Target = ImapConnection;

    fn deref(&self) -> &Self::Target {
        match self {
            Self::Main(inner) => std::ops::Deref::deref(inner),
            Self::Pool(inner) => std::ops::Deref::deref(inner),
        }
    }
}

impl std::ops::DerefMut for ConnectionMutexGuard<'_> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        match self {
            Self::Main(inner) => std::ops::DerefMut::deref_mut(inner),
            Self::Pool(inner) => std::ops::DerefMut::deref_mut(inner),
        }
    }
}

impl ConnectionMutex {
    #[inline]
    pub fn new(
        inner: ImapConnection,
        server_conf: ImapServerConf,
        uid_store: Arc<UIDStore>,
        use_connection_pool: bool,
    ) -> Self {
        let inner = inner.into();

        Self {
            inner,
            pool: [
                None.into(),
                None.into(),
                None.into(),
                None.into(),
                None.into(),
            ],
            server_conf,
            uid_store,
            use_connection_pool,
        }
    }

    #[inline]
    pub async fn lock(&self) -> Result<ConnectionMutexGuard<'_>> {
        let timeout = self.uid_store.timeout;
        if !self.use_connection_pool {
            return Ok(ConnectionMutexGuard::Main(
                timeout_fn(timeout, self.inner.lock()).await?,
            ));
        }
        // Fast check if main connection is available.
        if let Some(guard) = self.inner.try_lock() {
            return Ok(ConnectionMutexGuard::Main(guard));
        }

        async fn initialize_pool_conn_fn(
            i: usize,
            mutex: &ConnectionMutex,
        ) -> Result<ConnectionMutexGuard<'_>> {
            if let Some(dur) = mutex.uid_store.timeout {
                // Only begin potentially initializing a new connection if the main connection
                // has not been immediately available.
                smol::Timer::after(dur / 4).await;
            }
            let mut guard = timeout_fn(mutex.uid_store.timeout, mutex.pool[i].lock()).await?;
            if guard.is_none() {
                let mut new_pool_entry = ImapConnection::new(
                    mutex.server_conf.clone(),
                    format!("imap-connection-pool-{i}").into(),
                    mutex.uid_store.clone(),
                    false,
                );
                if let Err(err) =
                    timeout_fn(mutex.uid_store.timeout, new_pool_entry.connect()).await?
                {
                    log::trace!(
                        "{} Creation of new connection for connection pool failed: {}",
                        mutex.uid_store.account_name,
                        err
                    );
                    return Err(err);
                }
                *guard = Some(new_pool_entry);
                log::trace!(
                    "{} Created new pool connection #{}",
                    mutex.uid_store.account_name,
                    i,
                );
            }
            // At this point, `guard` points to a `Some(_)` value.
            Ok(ConnectionMutexGuard::Pool(FutureMutexGuard::map(
                guard,
                |o: &mut Option<ImapConnection>| {
                    // SAFETY: we checked if `guard` is None above and initialized it if it
                    // was.
                    unsafe { o.as_mut().unwrap_unchecked() }
                },
            )))
        }

        let main_fut = async {
            timeout_fn(timeout, self.inner.lock())
                .await
                .map(ConnectionMutexGuard::Main)
        };

        let (f0, f1, f2, f3, f4) = (
            initialize_pool_conn_fn(0, self),
            initialize_pool_conn_fn(1, self),
            initialize_pool_conn_fn(2, self),
            initialize_pool_conn_fn(3, self),
            initialize_pool_conn_fn(4, self),
        );
        futures::pin_mut!(main_fut);
        futures::pin_mut!(f0);
        futures::pin_mut!(f1);
        futures::pin_mut!(f2);
        futures::pin_mut!(f3);
        futures::pin_mut!(f4);
        match futures::future::select(futures::future::select_ok([f0, f1, f2, f3, f4]), main_fut)
            .await
        {
            // The main connection was the first available
            futures::future::Either::Right((Ok(main), _)) => Ok(main),
            // The main connection timed out, so fallback to waiting for a pool connection
            futures::future::Either::Right((Err(_), pool_fut)) => {
                let (res, _) = pool_fut.await?;
                Ok(res)
            }
            // A pool conn was the first available
            futures::future::Either::Left((Ok((res, _)), _main)) => Ok(res),
            // All pool connections were unavailable, so fallback to waiting for the main
            // connection
            futures::future::Either::Left((Err(_), main_fut)) => main_fut.await,
        }
    }
}

#[derive(Debug)]
pub struct ImapStream {
    pub cmd_id: Saturating<usize>,
    pub last_cmd: String,
    pub id: Cow<'static, str>,
    pub inner: Async<Connection>,
    pub protocol: ImapProtocol,
    pub timeout: Option<Duration>,
    pub buffer: VecDeque<u8>,
}

impl ImapStream {
    const MAXIMUM_BUFFER_SIZE: usize = 1024 * 1024 * 50;

    /// Connects and sets up TLS if necessary, but does not perform authentication.
    pub async fn new(
        server_conf: &ImapServerConf,
        id: Cow<'static, str>,
        uid_store: &UIDStore,
        send_state_changes: bool,
    ) -> Result<Self> {
        let hostname = server_conf
            .hostname
            .value_with_timeout(server_conf.timeout.unwrap_or(Duration::from_millis(100)))
            .await?;

        let inner = if server_conf.use_tls && !server_conf.use_starttls {
            if send_state_changes {
                (uid_store.event_consumer)(
                    uid_store.account_hash,
                    BackendEvent::AccountStateChange {
                        message: "Establishing TLS connection.".into(),
                    },
                );
            }
            let mut connector = TlsConnector::builder();
            if server_conf.danger_accept_invalid_certs {
                connector.danger_accept_invalid_certs(true);
            }
            let connector = connector
                .build()
                .chain_err_kind(ErrorKind::Network(NetworkErrorKind::InvalidTLSConnection))?;

            let socket = Async::new({
                let addr = (hostname.clone(), server_conf.port);
                let timeout = server_conf.timeout;
                let conn = Connection::new_tcp(
                    smol::unblock(move || tcp_stream_connect(addr, timeout)).await?,
                );
                conn.trace(server_conf.trace)
                    .with_id(format!("imap-{}", uid_store.account_name))
            })?;

            {
                let path = Arc::new(hostname.to_string());
                let conn = smol::unblock({
                    let socket = socket.into_inner()?;
                    let path = Arc::clone(&path);
                    move || {
                        let conn_result = connector.connect(&path, socket);
                        if let Err(native_tls::HandshakeError::WouldBlock(midhandshake_stream)) =
                            conn_result
                        {
                            let mut midhandshake_stream = Some(midhandshake_stream);
                            loop {
                                match midhandshake_stream.take().unwrap().handshake() {
                                    Ok(r) => {
                                        return Ok(r);
                                    }
                                    Err(native_tls::HandshakeError::WouldBlock(stream)) => {
                                        midhandshake_stream = Some(stream);
                                    }
                                    Err(err) => {
                                        return Err(Error::from(err).set_kind(ErrorKind::Network(
                                            NetworkErrorKind::InvalidTLSConnection,
                                        )));
                                    }
                                }
                            }
                        }
                        conn_result.chain_err_kind(ErrorKind::Network(
                            NetworkErrorKind::InvalidTLSConnection,
                        ))
                    }
                })
                .await
                .chain_err_summary(|| format!("Could not initiate TLS negotiation to {path}."))?;
                if send_state_changes {
                    (uid_store.event_consumer)(
                        uid_store.account_hash,
                        BackendEvent::AccountStateChange {
                            message: "Established TLS connection.".into(),
                        },
                    );
                }
                Async::new(Connection::new_tls(conn))
                    .chain_err_summary(|| format!("{path} connection failed."))
                    .chain_err_kind(ErrorKind::External)?
            }
        } else {
            Async::new({
                let addr = (hostname.clone(), server_conf.port);
                let timeout = server_conf.timeout;
                let conn = Connection::new_tcp(
                    smol::unblock(move || tcp_stream_connect(addr, timeout)).await?,
                );
                conn.trace(server_conf.trace)
                    .with_id(format!("imap-{}", uid_store.account_name))
            })?
        };
        if let Err(err) = inner
            .get_ref()
            .set_keepalive(Some(Duration::new(60 * 35, 0)))
        {
            log::warn!("Could not set TCP keepalive in IMAP connection: {err}");
        }
        Ok(Self {
            cmd_id: Saturating(1),
            last_cmd: String::with_capacity(128),
            id,
            inner,
            protocol: server_conf.protocol,
            timeout: server_conf.timeout,
            buffer: vec![0; 16 * Connection::IO_BUF_SIZE].into(),
        })
    }

    pub async fn read_lines(
        &mut self,
        ret: &mut Vec<u8>,
        termination_string: Option<&[u8]>,
        keep_termination_string: bool,
    ) -> Result<()> {
        let termination_string = termination_string.filter(|t| !t.is_empty());
        let mut buf: Vec<u8> = vec![0; Connection::IO_BUF_SIZE];
        ret.clear();
        let mut last_line_idx: usize = 0;
        loop {
            match timeout_fn(self.timeout, self.inner.read(&mut buf)).await? {
                Ok(0) => break,
                Ok(b) => {
                    ret.extend_from_slice(&buf[0..b]);
                    if let Some(mut pos) = ret[last_line_idx..].rfind("\r\n") {
                        if ret[last_line_idx..].starts_with(b"* BYE") {
                            return Err(Error::new("Disconnected")
                                .set_kind(ErrorKind::Network(NetworkErrorKind::ConnectionFailed)));
                        }
                        if let Some(prev_line) =
                            ret[last_line_idx..pos + last_line_idx].rfind(b"\r\n")
                        {
                            last_line_idx += prev_line + b"\r\n".len();
                            pos -= prev_line + b"\r\n".len();
                        }
                        if Some(pos + b"\r\n".len()) == ret.get(last_line_idx..).map(|r| r.len()) {
                            if let Some(seq) = termination_string {
                                // Some servers erroneously send "+" CRLF instead of "+" SP CRLF,
                                // see https://github.com/modern-email/defects/issues/7
                                if ret[last_line_idx..].starts_with(seq)
                                    || (seq == b"+ " && ret[last_line_idx..].starts_with(b"+"))
                                {
                                    if !keep_termination_string {
                                        ret.truncate(last_line_idx);
                                    }
                                    break;
                                }
                            } else {
                                break;
                            }
                        }
                        last_line_idx += pos + b"\r\n".len();
                    }
                }
                Err(err) => {
                    return Err(Error::from(err));
                }
            }
        }
        Ok(())
    }

    pub async fn wait_for_continuation_request(&mut self) -> Result<()> {
        let mut ret = Vec::new();
        self.read_lines(&mut ret, Some(b"+ "), false).await?;
        Ok(())
    }

    pub async fn send_command(&mut self, body: CommandBody<'_>) -> Result<usize> {
        timeout_fn(self.timeout, async {
            let command = {
                let tag = Tag::unvalidated(format!("M{}", self.cmd_id));

                Command { tag, body }
            };

            for action in CommandCodec::default().encode(&command) {
                match action {
                    Fragment::Line { data } => {
                        self.inner.write_all(&data).await?;
                    }
                    Fragment::Literal { data, mode } => {
                        // We only need to wait for a continuation request when we are about to
                        // send a synchronizing literal, i.e., when not using LITERAL+.
                        if mode == LiteralMode::Sync {
                            self.wait_for_continuation_request().await?;
                        }
                        self.inner.write_all(&data).await?;
                    }
                }
                // Note: This is required for compression to work...
                self.inner.flush().await?;
            }

            match self.protocol {
                ImapProtocol::IMAP { .. } => {
                    self.last_cmd.clear();
                    if matches!(command.body, CommandBody::Login { .. }) {
                        _ = write!(&mut self.last_cmd, "M{} LOGIN ..", self.cmd_id);
                        imap_log!(trace, self, "sent: M{} LOGIN ..", self.cmd_id);
                    } else if matches!(command.body, CommandBody::Authenticate { .. }) {
                        _ = write!(&mut self.last_cmd, "M{} AUTHENTICATE ..", self.cmd_id);
                        imap_log!(trace, self, "sent: M{} AUTHENTICATE ..", self.cmd_id);
                    } else {
                        _ = write!(&mut self.last_cmd, "M{} {:?}", self.cmd_id, command.body);
                        imap_log!(trace, self, "sent: M{} {:?}", self.cmd_id, command.body);
                    }
                }
                ImapProtocol::ManageSieve => {}
            }
            let ret = self.cmd_id.0;
            self.cmd_id += 1;

            Ok(ret)
        })
        .await?
    }

    pub async fn send_command_raw(&mut self, command: &[u8]) -> Result<usize> {
        timeout_fn(self.timeout, async move {
            let command = command.trim();
            match self.protocol {
                ImapProtocol::IMAP { .. } => {
                    self.inner.write_all(b"M").await?;
                    self.inner
                        .write_all(self.cmd_id.to_string().as_bytes())
                        .await?;
                    self.inner.write_all(b" ").await?;
                }
                ImapProtocol::ManageSieve => {}
            }

            self.inner.write_all(command).await?;
            self.inner.write_all(b"\r\n").await?;
            self.inner.flush().await?;
            match self.protocol {
                ImapProtocol::IMAP { .. } => {
                    self.last_cmd.clear();
                    if command.starts_with(b"LOGIN") {
                        _ = write!(&mut self.last_cmd, "M{} LOGIN ..", self.cmd_id);
                        imap_log!(trace, self, "sent: M{} LOGIN ..", self.cmd_id);
                    } else if command.starts_with(b"AUTHENTICATE") {
                        _ = write!(&mut self.last_cmd, "M{} AUTHENTICATE ..", self.cmd_id);
                        imap_log!(trace, self, "sent: M{} AUTHENTICATE ..", self.cmd_id);
                    } else {
                        let command = String::from_utf8_lossy(command);
                        _ = write!(&mut self.last_cmd, "M{} {command}", self.cmd_id);
                        imap_log!(trace, self, "sent: M{} {}", self.cmd_id, command);
                    }
                }
                ImapProtocol::ManageSieve => {}
            }
            let ret = self.cmd_id.0;
            self.cmd_id += 1;
            Ok(ret)
        })
        .await?
    }

    pub async fn send_raw(&mut self, raw: &[u8]) -> Result<()> {
        self.inner.write_all(raw).await?;
        self.inner.write_all(b"\r\n").await?;
        self.inner.flush().await?;
        Ok(())
    }

    pub async fn read_response(
        &mut self,
        state: &mut ImapConnectionState,
        tag: usize,
    ) -> Result<StatusBody<'static>> {
        use std::ops::ControlFlow;

        use imap_codec::{decode::Decoder as _, ResponseCodec};
        use imap_types::response::{Response, Status};

        let Self {
            inner,
            buffer,
            timeout,
            last_cmd,
            ..
        } = self;
        let codec = ResponseCodec::new();

        let mut idx = 0;
        loop {
            if idx >= buffer.len() {
                let new_len = (buffer.len() * 2).min(Self::MAXIMUM_BUFFER_SIZE);
                buffer.resize(new_len, 0);
            }
            let slice = buffer.make_contiguous();
            match timeout_fn(*timeout, inner.read(&mut slice[idx..])).await? {
                Ok(0) => {
                    return Err(Error::new("Disconnected")
                        .set_kind(ErrorKind::Network(NetworkErrorKind::ConnectionFailed)))
                }
                Ok(b) => {
                    idx += b;
                    let mut end = idx;
                    'decode_loop: while end > 0 {
                        let slice = buffer.make_contiguous();
                        match codec.decode(&slice[..end]) {
                            Ok((rest, response)) => {
                                let retval: ControlFlow<Result<StatusBody<'static>>> =
                                    match response {
                                        Response::CommandContinuationRequest(
                                            command_continuation_request,
                                        ) => {
                                            return Err(Error::new(
                                                "Received unexpected command continuation request \
                                                 from IMAP server",
                                            )
                                            .set_details(format!(
                                                "Last sent command was: {last_cmd}"
                                            ))
                                            .set_details(format!(
                                                "Received server data was: \
                                                 {command_continuation_request:?}"
                                            ))
                                            .set_kind(ErrorKind::Bug));
                                        }
                                        Response::Data(data) => {
                                            if let Err(err) = state.process(data).await {
                                                ControlFlow::Break(Err(err))
                                            } else {
                                                ControlFlow::Continue(())
                                            }
                                        }
                                        Response::Status(Status::Untagged(status)) => {
                                            let processed = state
                                                .process_code(status.code.as_ref(), &status.text)
                                                .await;
                                            match status.kind {
                                                StatusKind::Ok => {
                                                    // Informational message
                                                    if let Err(err) = processed {
                                                        log::trace!("{err}");
                                                    }
                                                    ControlFlow::Continue(())
                                                }
                                                StatusKind::No => {
                                                    // Warning message, e.g.
                                                    // `* NO [UIDNOTSTICKY] Non-persistent UIDs`
                                                    if let Err(err) = processed {
                                                        log::trace!("{err}");
                                                    }
                                                    ControlFlow::Continue(())
                                                }
                                                StatusKind::Bad => {
                                                    if let Err(err) = processed {
                                                        ControlFlow::Break(Err(err))
                                                    } else {
                                                        ControlFlow::Break(Ok(status.into_static()))
                                                    }
                                                }
                                            }
                                        }
                                        Response::Status(Status::Bye(bye)) => {
                                            ControlFlow::Break(Err(Error::new("Disconnected")
                                                .set_details(format!("{bye:?}"))
                                                .set_kind(ErrorKind::Network(
                                                    NetworkErrorKind::ConnectionFailed,
                                                ))))
                                        }
                                        Response::Status(Status::Tagged(status)) => {
                                            if let Err(err) = state
                                                .process_code(
                                                    status.body.code.as_ref(),
                                                    &status.body.text,
                                                )
                                                .await
                                            {
                                                ControlFlow::Break(Err(err))
                                            } else {
                                                let t = status
                                                    .tag
                                                    .inner()
                                                    .strip_prefix("M")
                                                    .unwrap()
                                                    .parse::<usize>()
                                                    .unwrap();
                                                if t == tag {
                                                    ControlFlow::Break(Ok(status
                                                        .body
                                                        .into_static()))
                                                } else if t < tag {
                                                    ControlFlow::Continue(())
                                                } else {
                                                    log::error!(
                                                        "Received unexpected tag response for tag \
                                                         {:?} while waiting for M{tag}",
                                                        status.tag.inner()
                                                    );
                                                    ControlFlow::Break(Err(Error::new(
                                                        "Disconnected",
                                                    )
                                                    .set_details(format!(
                                                        "Received unexpected tag response for tag \
                                                         {:?} while waiting for M{tag}",
                                                        status.tag.inner()
                                                    ))
                                                    .set_kind(ErrorKind::Network(
                                                        NetworkErrorKind::ConnectionFailed,
                                                    ))))
                                                }
                                            }
                                        }
                                    };
                                let until = idx - rest.len();

                                end -= until;
                                idx -= until;
                                slice[..until].fill(0);
                                buffer.rotate_left(until);
                                if let Some(retval) = retval.break_value() {
                                    return retval;
                                }
                            }
                            Err(imap_codec::decode::ResponseDecodeError::Incomplete) => {
                                break 'decode_loop;
                            }
                            Err(imap_codec::decode::ResponseDecodeError::LiteralFound {
                                ..
                            }) => {
                                break 'decode_loop;
                            }
                            Err(other @ imap_codec::decode::ResponseDecodeError::Failed) => {
                                log::debug!(
                                    "{other:?} buffer: {:?}",
                                    String::from_utf8_lossy(&slice[..end]).trim_end_matches('\0')
                                );
                                return Err(Error::new("Disconnected").set_kind(
                                    ErrorKind::Network(NetworkErrorKind::ConnectionFailed),
                                ));
                            }
                        }
                    }
                }
                Err(err) => {
                    return Err(Error::from(err));
                }
            }
        }
    }

    pub async fn read_greeting(&mut self, state: &mut ImapConnectionState) -> Result<()> {
        use imap_codec::{decode::Decoder as _, imap_types::response::GreetingKind, GreetingCodec};

        if matches!(state.server_conf.protocol, ImapProtocol::ManageSieve) {
            let mut res = vec![];
            self.read_lines(&mut res, None, true).await?;
            if !res.split_rn().into_iter().any(|l| l.starts_with(b"OK")) {
                return Err(
                    Error::new("Could not connect to ManageSieve server").set_details(format!(
                        "Server did not reply with `OK`, it replied with: {:?}",
                        String::from_utf8_lossy(&res)
                    )),
                );
            }
            return Ok(());
        }
        let Self {
            inner,
            buffer,
            timeout,
            ..
        } = self;
        let codec = GreetingCodec::new();

        let mut idx = 0;
        loop {
            if idx >= buffer.len() {
                let new_len = (buffer.len() * 2).min(Self::MAXIMUM_BUFFER_SIZE);
                buffer.resize(new_len, 0);
            }
            let slice = buffer.make_contiguous();
            match timeout_fn(*timeout, inner.read(&mut slice[idx..])).await? {
                Ok(0) => {
                    return Err(Error::new("Disconnected")
                        .set_kind(ErrorKind::Network(NetworkErrorKind::ConnectionFailed)))
                }
                Ok(b) => {
                    idx += b;
                    let mut end = idx;
                    'decode_loop: while end > 0 {
                        let slice = buffer.make_contiguous();
                        match codec.decode(&slice[..end]) {
                            Ok((rest, response)) => {
                                let retval = match response.kind {
                                    GreetingKind::Ok => Ok(()),
                                    GreetingKind::PreAuth => {
                                        state.auth = ImapAuthState::Preauthed;
                                        if state.send_state_changes {
                                            (state.uid_store.event_consumer)(
                                                state.uid_store.account_hash,
                                                BackendEvent::AccountStateChange {
                                                    message: format!(
                                                        "Connection was automatically \
                                                         authenticated by server: {preauth_msg}",
                                                        preauth_msg = response.text
                                                    )
                                                    .into(),
                                                },
                                            );
                                        }
                                        Ok(())
                                    }
                                    GreetingKind::Bye => Err(Error::new("Disconnected")
                                        .set_details(format!("{response:?}"))
                                        .set_kind(ErrorKind::Network(
                                            NetworkErrorKind::ConnectionFailed,
                                        ))),
                                };
                                let until = idx - rest.len();
                                state
                                    .process_code(response.code.as_ref(), &response.text)
                                    .await?;
                                if retval.is_err() || rest.is_empty() {
                                    return retval;
                                }

                                end -= until;
                                slice[..until].fill(0);
                                buffer.rotate_left(until);
                            }
                            Err(imap_codec::decode::GreetingDecodeError::Incomplete) => {
                                break 'decode_loop;
                            }
                            Err(other) => {
                                log::debug!(
                                    "{other:?} buffer: {:?}",
                                    String::from_utf8_lossy(&slice[..end]).trim_end_matches('\0')
                                );
                                return Err(Error::new("Disconnected").set_kind(
                                    ErrorKind::Network(NetworkErrorKind::ConnectionFailed),
                                ));
                            }
                        }
                    }
                }
                Err(err) => {
                    return Err(Error::from(err));
                }
            }
        }
    }
}

#[derive(Default, Debug)]
pub enum ImapAuthState {
    #[default]
    None,
    Preauthed,
    Authed,
}

#[derive(Debug)]
pub enum ImapTodo {
    RefreshMsn {
        mailbox_hash: MailboxHash,
    },
    Exists {
        mailbox_hash: MailboxHash,
        exists: u32,
    },
}

#[derive(Debug)]
pub struct ImapConnectionState {
    pub server_conf: ImapServerConf,
    pub uid_store: Arc<UIDStore>,
    pub msn_index: HashMap<MailboxHash, super::MessageSequenceNumberMap>,
    pub forward_untagged_responses: Option<Vec<RefreshEvent>>,
    pub events: VecDeque<BackendEvent>,
    pub todos: VecDeque<ImapTodo>,
    pub current_mailbox: MailboxSelection,
    pub send_state_changes: bool,
    /// `(numbers, MODSEQ)`
    pub last_search_results: Option<(Vec<NonZeroU32>, Option<NonZeroU64>)>,
    pub auth: ImapAuthState,
}

impl ImapConnectionState {
    #[inline]
    pub fn add_refresh_event(&self, ev: RefreshEvent) {
        self.add_backend_event(BackendEvent::Refresh(ev));
    }

    #[inline]
    pub fn add_backend_event(&self, ev: BackendEvent) {
        (self.uid_store.event_consumer)(self.uid_store.account_hash, ev);
    }

    pub fn reset(&mut self) {
        self.msn_index.clear();
        self.current_mailbox = MailboxSelection::None;
        self.last_search_results = None;
        self.auth = ImapAuthState::None;
        self.uid_store.offline_cache.lock().unwrap().take();
    }

    pub async fn process(&mut self, data: imap_types::response::Data<'_>) -> Result<()> {
        use imap_types::response::Data;

        match data {
            Data::Capability(c) => {
                self.uid_store
                    .capabilities
                    .lock()
                    .unwrap()
                    .extend(c.into_iter().map(IntoStatic::into_static));
            }
            Data::List {
                items,
                delimiter,
                mailbox,
            } => {
                use imap_types::mailbox::Mailbox;

                let mut mailboxes = self.uid_store.mailboxes.lock().await;
                let imap_path = match &mailbox {
                    Mailbox::Inbox => "INBOX".to_string(),
                    Mailbox::Other(other) => {
                        String::from_utf8(other.inner().as_ref().to_vec()).unwrap()
                    }
                };
                let hash = MailboxHash::from_bytes(imap_path.as_bytes());

                let mut f = mailboxes.remove(&hash).unwrap_or_else(|| ImapMailbox {
                    no_select: false,
                    is_subscribed: false,
                    ..ImapMailbox::default()
                });
                f.hash = hash;
                f.imap_path = imap_path;
                if mailbox == Mailbox::Inbox {
                    f.is_subscribed = true;
                    let _ = f.set_special_usage(SpecialUsageMailbox::Inbox);
                }
                for item in items {
                    use imap_types::flag::FlagNameAttribute;

                    match item {
                        FlagNameAttribute::Noinferiors => {}
                        FlagNameAttribute::Noselect => {
                            f.no_select = true;
                        }
                        FlagNameAttribute::Marked | FlagNameAttribute::Unmarked => {}
                        ext @ FlagNameAttribute::Extension(_) => {
                            if ext == FlagNameAttribute::from(Atom::unvalidated("Sent")) {
                                _ = f.set_special_usage(SpecialUsageMailbox::Sent);
                            } else if ext == FlagNameAttribute::from(Atom::unvalidated("Junk")) {
                                _ = f.set_special_usage(SpecialUsageMailbox::Junk);
                            } else if ext == FlagNameAttribute::from(Atom::unvalidated("Trash")) {
                                _ = f.set_special_usage(SpecialUsageMailbox::Trash);
                            } else if ext == FlagNameAttribute::from(Atom::unvalidated("Drafts")) {
                                _ = f.set_special_usage(SpecialUsageMailbox::Drafts);
                            } else if ext == FlagNameAttribute::from(Atom::unvalidated("Flagged")) {
                                _ = f.set_special_usage(SpecialUsageMailbox::Flagged);
                            } else if ext == FlagNameAttribute::from(Atom::unvalidated("Archive")) {
                                _ = f.set_special_usage(SpecialUsageMailbox::Archive);
                            } else {
                                if log::log_enabled!(log::Level::Debug)
                                    && ![
                                        FlagNameAttribute::from(Atom::unvalidated("NonExistent")),
                                        FlagNameAttribute::from(Atom::unvalidated("HasNoChildren")),
                                        FlagNameAttribute::from(Atom::unvalidated("Memos")),
                                        FlagNameAttribute::from(Atom::unvalidated("HasChildren")),
                                    ]
                                    .contains(&ext)
                                {
                                    log::debug!("Unrecognized flag name attribute: {ext:?}");
                                }
                            }
                        }
                    }
                }
                let delimiter = delimiter.map(|q| q.inner()).unwrap_or('/');
                f.path = if delimiter == '/' {
                    f.imap_path.clone()
                } else {
                    f.imap_path.replace(delimiter, "/")
                };
                f.name = if let Some(pos) = f
                    .imap_path
                    .as_bytes()
                    .iter()
                    .rposition(|&c| c == delimiter as u8)
                {
                    f.parent = Some(MailboxHash::from_bytes(&f.imap_path.as_bytes()[..pos]));
                    f.imap_path[pos + 1..].to_string()
                } else {
                    f.imap_path.clone()
                };
                f.separator = delimiter as u8;
                let mut mailbox = f;
                if let Some(parent) = mailbox.parent {
                    if let std::collections::hash_map::Entry::Vacant(e) = mailboxes.entry(parent) {
                        /* Insert dummy parent entry, populating only the children field. Later
                         * when we encounter the parent entry we will swap its children with
                         * dummy's */
                        e.insert(ImapMailbox {
                            children: vec![mailbox.hash],
                            ..ImapMailbox::default()
                        });
                    } else {
                        mailboxes
                            .entry(parent)
                            .and_modify(|e| e.children.push(mailbox.hash));
                    }
                }
                if let std::collections::hash_map::Entry::Vacant(e) = mailboxes.entry(mailbox.hash)
                {
                    e.insert(mailbox);
                } else {
                    let entry = mailboxes.entry(mailbox.hash).or_default();
                    std::mem::swap(&mut entry.children, &mut mailbox.children);
                    *entry = mailbox;
                }
            }
            Data::Lsub {
                items,
                delimiter,
                mailbox,
            } => {
                use imap_types::mailbox::Mailbox;
                let mut mailboxes = self.uid_store.mailboxes.lock().await;
                let imap_path = match &mailbox {
                    Mailbox::Inbox => "INBOX".to_string(),
                    Mailbox::Other(other) => {
                        String::from_utf8(other.inner().as_ref().to_vec()).unwrap()
                    }
                };
                let hash = MailboxHash::from_bytes(imap_path.as_bytes());

                let mut f = mailboxes.remove(&hash).unwrap_or_else(|| ImapMailbox {
                    no_select: false,
                    is_subscribed: false,
                    ..ImapMailbox::default()
                });
                f.hash = hash;
                f.imap_path = imap_path;
                let delimiter = delimiter.map(|q| q.inner()).unwrap_or('/');
                f.path = if delimiter == '/' {
                    f.imap_path.clone()
                } else {
                    f.imap_path.replace(delimiter, "/")
                };
                f.name = if let Some(pos) = f
                    .imap_path
                    .as_bytes()
                    .iter()
                    .rposition(|&c| c == delimiter as u8)
                {
                    f.parent = Some(MailboxHash::from_bytes(&f.imap_path.as_bytes()[..pos]));
                    f.imap_path[pos + 1..].to_string()
                } else {
                    f.imap_path.clone()
                };
                f.separator = delimiter as u8;
                f.is_subscribed = true;
                if mailbox == Mailbox::Inbox {
                    let _ = f.set_special_usage(SpecialUsageMailbox::Inbox);
                }
                for item in items {
                    use imap_types::flag::FlagNameAttribute;

                    match item {
                        FlagNameAttribute::Noinferiors => {}
                        FlagNameAttribute::Noselect => {
                            f.no_select = true;
                        }
                        FlagNameAttribute::Marked | FlagNameAttribute::Unmarked => {}
                        ext @ FlagNameAttribute::Extension(_) => {
                            if ext == FlagNameAttribute::from(Atom::unvalidated("Sent")) {
                                _ = f.set_special_usage(SpecialUsageMailbox::Sent);
                            } else if ext == FlagNameAttribute::from(Atom::unvalidated("Junk")) {
                                _ = f.set_special_usage(SpecialUsageMailbox::Junk);
                            } else if ext == FlagNameAttribute::from(Atom::unvalidated("Trash")) {
                                _ = f.set_special_usage(SpecialUsageMailbox::Trash);
                            } else if ext == FlagNameAttribute::from(Atom::unvalidated("Drafts")) {
                                _ = f.set_special_usage(SpecialUsageMailbox::Drafts);
                            } else if ext == FlagNameAttribute::from(Atom::unvalidated("Flagged")) {
                                _ = f.set_special_usage(SpecialUsageMailbox::Flagged);
                            } else if ext == FlagNameAttribute::from(Atom::unvalidated("Archive")) {
                                _ = f.set_special_usage(SpecialUsageMailbox::Archive);
                            } else {
                                if log::log_enabled!(log::Level::Debug)
                                    && ![
                                        FlagNameAttribute::from(Atom::unvalidated("NonExistent")),
                                        FlagNameAttribute::from(Atom::unvalidated("HasNoChildren")),
                                        FlagNameAttribute::from(Atom::unvalidated("Memos")),
                                        FlagNameAttribute::from(Atom::unvalidated("HasChildren")),
                                    ]
                                    .contains(&ext)
                                {
                                    log::debug!("Unrecognized flag name attribute: {ext:?}");
                                }
                            }
                        }
                    }
                }
                mailboxes.insert(hash, f);
            }
            Data::Status { mailbox, items } => {
                use imap_types::mailbox::Mailbox;
                let mut mailboxes = self.uid_store.mailboxes.lock().await;
                let imap_path = match &mailbox {
                    Mailbox::Inbox => "INBOX".to_string(),
                    Mailbox::Other(other) => {
                        String::from_utf8(other.inner().as_ref().to_vec()).unwrap()
                    }
                };
                let hash = MailboxHash::from_bytes(imap_path.as_bytes());

                let mut f = mailboxes.remove(&hash).unwrap_or_else(|| ImapMailbox {
                    no_select: false,
                    is_subscribed: false,
                    ..ImapMailbox::default()
                });
                f.hash = hash;
                f.imap_path = imap_path;
                let delimiter = '/';
                f.path = f.imap_path.clone();
                f.name = if let Some(pos) = f
                    .imap_path
                    .as_bytes()
                    .iter()
                    .rposition(|&c| c == delimiter as u8)
                {
                    f.parent = Some(MailboxHash::from_bytes(&f.imap_path.as_bytes()[..pos]));
                    f.imap_path[pos + 1..].to_string()
                } else {
                    f.imap_path.clone()
                };
                f.separator = delimiter as u8;
                {
                    let mut counters = f.counters.lock().unwrap();
                    for item in items.as_ref() {
                        match item {
                            StatusDataItem::Messages(total) => {
                                if counters.total.len() != *total as usize {
                                    counters.total.set_not_yet_seen(*total as usize);
                                }
                            }
                            StatusDataItem::Recent(_)
                            | StatusDataItem::UidNext(_)
                            | StatusDataItem::UidValidity(_) => {}
                            StatusDataItem::Unseen(unseen) => {
                                if counters.unseen.len() != *unseen as usize {
                                    counters.unseen.set_not_yet_seen(*unseen as usize);
                                }
                            }
                            StatusDataItem::Deleted(_) | StatusDataItem::DeletedStorage(_) => {}
                            StatusDataItem::HighestModSeq(modseq) => {
                                if let MailboxSelection::Select {
                                    mailbox_hash: _,
                                    latest_response,
                                    ..
                                }
                                | MailboxSelection::Examine {
                                    mailbox_hash: _,
                                    latest_response,
                                    ..
                                } = &mut self.current_mailbox
                                {
                                    latest_response.highestmodseq = Some((*modseq).try_into());
                                }
                            }
                        }
                    }
                }
                mailboxes.insert(hash, f);
            }
            Data::Search(numbers, modseq) => {
                self.last_search_results = Some((numbers, modseq));
            }
            Data::Sort(a, b) => {
                log::warn!("Got an unexpected SORT response: {a:?} {b:?}");
            }
            Data::Thread(threads) => {
                log::warn!("Got an unexpected THREAD response: {threads:?}");
            }
            Data::Flags(flags) => {
                let (MailboxSelection::Select {
                    mailbox_hash: _,
                    latest_response,
                    ..
                }
                | MailboxSelection::Examine {
                    mailbox_hash: _,
                    latest_response,
                    ..
                }) = &mut self.current_mailbox
                else {
                    return Ok(());
                };
                for flag in flags {
                    match flag {
                        ImapCodecFlag::Answered => {
                            latest_response.flags.0.set(Flag::REPLIED, true);
                        }
                        ImapCodecFlag::Deleted => {
                            latest_response.flags.0.set(Flag::TRASHED, true);
                        }
                        ImapCodecFlag::Draft => {
                            latest_response.flags.0.set(Flag::DRAFT, true);
                        }
                        ImapCodecFlag::Flagged => {
                            latest_response.flags.0.set(Flag::FLAGGED, true);
                        }
                        ImapCodecFlag::Seen => {
                            latest_response.flags.0.set(Flag::SEEN, true);
                        }
                        ImapCodecFlag::Extension(_) => {}
                        ImapCodecFlag::Keyword(atom) => {
                            latest_response.flags.1.push(atom.to_string());
                        }
                    }
                }
            }
            Data::Exists(exists) => {
                let (MailboxSelection::Select {
                    mailbox_hash,
                    latest_response,
                    finished,
                }
                | MailboxSelection::Examine {
                    mailbox_hash,
                    latest_response,
                    finished,
                }) = &mut self.current_mailbox
                else {
                    return Ok(());
                };
                latest_response.exists = exists;
                {
                    let mailboxes = self.uid_store.mailboxes.lock().await;
                    let mailbox = &mailboxes[mailbox_hash];
                    let mut counters = mailbox.counters.lock().unwrap();
                    if counters.total.len() != exists as usize {
                        counters.total.set_not_yet_seen(exists as usize);
                    }
                }
                if *finished {
                    self.todos.push_back(ImapTodo::Exists {
                        mailbox_hash: *mailbox_hash,
                        exists,
                    });
                }
            }
            Data::Recent(recent) => {
                let (MailboxSelection::Select {
                    mailbox_hash: _,
                    latest_response,
                    ..
                }
                | MailboxSelection::Examine {
                    mailbox_hash: _,
                    latest_response,
                    ..
                }) = &mut self.current_mailbox
                else {
                    return Ok(());
                };
                latest_response.recent = recent;
            }
            Data::Expunge(seq) => {
                let (MailboxSelection::Select { mailbox_hash, .. }
                | MailboxSelection::Examine { mailbox_hash, .. }) = self.current_mailbox
                else {
                    return Ok(());
                };
                let Some(deleted_uid) = self
                    .msn_index
                    .get_mut(&mailbox_hash)
                    .and_then(|msn_index| msn_index.expunge(&seq))
                else {
                    return Ok(());
                };
                let Some(deleted_hash) = self
                    .uid_store
                    .uid_index
                    .lock()
                    .unwrap()
                    .remove(&(mailbox_hash, deleted_uid))
                else {
                    // It was already removed from a different connection.
                    return Ok(());
                };
                self.uid_store
                    .hash_index
                    .lock()
                    .unwrap()
                    .remove(&deleted_hash);
                let pair = [(
                    deleted_uid,
                    RefreshEvent {
                        account_hash: self.uid_store.account_hash,
                        mailbox_hash,
                        kind: RefreshEventKind::Remove(deleted_hash),
                    },
                )];
                if let Err(err) = self
                    .uid_store
                    .update(mailbox_hash, &pair)
                    .or_else(ignore_not_found)
                {
                    log::error!(
                        "Could not update cache for mailbox_hash = {:?} uid = {:?}, events = \
                         {:?}: err = {}",
                        mailbox_hash,
                        deleted_uid,
                        pair,
                        err
                    );
                }
                let [(_, event)] = pair;
                {
                    let mailboxes = self.uid_store.mailboxes.lock().await;
                    let mailbox = &mailboxes[&mailbox_hash];
                    let mut counters = mailbox.counters.lock().unwrap();
                    counters.total.remove(deleted_hash);
                    counters.unseen.remove(deleted_hash);
                }
                self.uid_store
                    .data_items
                    .lock()
                    .unwrap()
                    .remove(&(mailbox_hash, deleted_uid));
                if let Some(forward_untagged_responses) = &mut self.forward_untagged_responses {
                    forward_untagged_responses.push(event);
                } else {
                    self.events.push_back(event.into());
                }
            }
            Data::Fetch { seq, items } => {
                use imap_types::fetch::MessageDataItem;

                let (MailboxSelection::Select { mailbox_hash, .. }
                | MailboxSelection::Examine { mailbox_hash, .. }) = self.current_mailbox
                else {
                    return Ok(());
                };
                let msn_index = self.msn_index.entry(mailbox_hash).or_default();
                // determine uid from either UID in `items` or from translating `seq` from
                // msn_index
                let uid: Option<UID> = items
                    .as_ref()
                    .iter()
                    .find_map(|i| match i {
                        MessageDataItem::Uid(uid) => Some(*uid),
                        _ => None,
                    })
                    .or_else(|| msn_index.get(&seq).copied());
                let Some(uid) = uid else {
                    return Ok(());
                };
                msn_index.insert(seq, uid);
                // Figure out what data items we got from the FETCH response
                let new_flags_item = items.as_ref().iter().find_map(|i| match i {
                    MessageDataItem::Flags(flag_items) => Some(flag_items),
                    _ => None,
                });
                let new_env_item = items.as_ref().iter().find_map(|i| match i {
                    MessageDataItem::Envelope(env_item) => Some(env_item),
                    _ => None,
                });
                let new_bodystructure_item = items.as_ref().iter().find_map(|i| match i {
                    MessageDataItem::BodyStructure(b) => Some(b),
                    _ => None,
                });
                let is_seen: Option<bool> = new_flags_item.map(|flag_items| {
                    flag_items.contains(&imap_types::flag::FlagFetch::Flag(ImapCodecFlag::Seen))
                });
                let env_hash = {
                    let mailboxes = self.uid_store.mailboxes.lock().await;
                    let mailbox = &mailboxes[&mailbox_hash];

                    let env_hash = generate_envelope_hash(mailbox.imap_path(), &uid);

                    let mut counters = mailbox.counters.lock().unwrap();
                    counters.total.insert_existing(env_hash);
                    if let Some(is_seen) = is_seen {
                        if is_seen {
                            counters.unseen.remove(env_hash);
                        } else {
                            counters.unseen.insert_existing(env_hash);
                        }
                    }
                    env_hash
                };
                self.uid_store
                    .hash_index
                    .lock()
                    .unwrap()
                    .insert(env_hash, (uid, mailbox_hash));
                self.uid_store
                    .uid_index
                    .lock()
                    .unwrap()
                    .insert((mailbox_hash, uid), env_hash);

                macro_rules! queue_refresh_event {
                    ($ev:expr) => {{
                        let ev: RefreshEvent = $ev;
                        let pair = [(uid, ev)];
                        if let Err(err) = self
                            .uid_store
                            .update(mailbox_hash, &pair)
                            .or_else(ignore_not_found)
                        {
                            log::error!(
                                "Could not update cache for mailbox_hash = {mailbox_hash:?} uid = \
                                 {uid:?}, events = {pair:?}: err = {err:?}",
                            );
                        }
                        let [(_, ev)] = pair;
                        if let Some(mut forward_untagged_responses) =
                            self.forward_untagged_responses.take()
                        {
                            forward_untagged_responses.push(ev);
                            self.forward_untagged_responses = Some(forward_untagged_responses);
                        } else {
                            self.events.push_back(ev.into());
                        }
                    }};
                }

                let cenv = self.uid_store.envelopes.lock().unwrap().remove(&env_hash);
                if let Some(mut cenv) = cenv {
                    if let Some(flags) = new_flags_item {
                        if let Some(new) = cenv.inner.set_flags_from_fetch(flags, &self.uid_store) {
                            queue_refresh_event!(RefreshEvent {
                                account_hash: self.uid_store.account_hash,
                                mailbox_hash,
                                kind: RefreshEventKind::NewFlags(env_hash, new),
                            });
                        }
                    }
                    if let Some(bodystructure) = new_bodystructure_item {
                        let had_attachments = cenv.inner.has_attachments;
                        if had_attachments
                            != cenv.inner.set_has_attachments_from_fetch(bodystructure)
                        {
                            queue_refresh_event!(RefreshEvent {
                                account_hash: self.uid_store.account_hash,
                                mailbox_hash,
                                kind: RefreshEventKind::Update(
                                    env_hash,
                                    Box::new(cenv.inner.clone())
                                ),
                            });
                        }
                    }
                    self.uid_store
                        .envelopes
                        .lock()
                        .unwrap()
                        .insert(env_hash, cenv);
                } else {
                    // New envelope
                    if let Some(env_item) = new_env_item {
                        use crate::email::Envelope;
                        let mut env: Envelope = <Envelope as From<_>>::from(env_item);
                        env.set_hash(env_hash);
                        if let Some(flags) = new_flags_item {
                            env.set_flags_from_fetch(flags, &self.uid_store);
                        }
                        if let Some(bodystructure) = new_bodystructure_item {
                            env.set_has_attachments_from_fetch(bodystructure);
                        }
                        while let Some(MessageDataItem::BodyExt {
                            section:
                                Some(imap_types::fetch::Section::HeaderFields(None, field_names)),
                            origin: None,
                            data,
                        }) = items
                            .as_ref()
                            .iter()
                            .find(|i| matches!(i, MessageDataItem::BodyExt { .. }))
                        {
                            if env.set_references_from_fetch(field_names.as_ref(), data) {
                                break;
                            }
                        }
                        queue_refresh_event!(RefreshEvent {
                            account_hash: self.uid_store.account_hash,
                            mailbox_hash,
                            kind: RefreshEventKind::Create(Box::new(env)),
                        });
                    }
                }

                let mut data_items_lck = self.uid_store.data_items.lock().unwrap();

                let data_items = data_items_lck.entry((mailbox_hash, uid)).or_default();
                for item in items {
                    data_items.insert(item.into_static());
                }
            }
            Data::Enabled { capabilities: _ }
            | Data::Quota { root: _, quotas: _ }
            | Data::QuotaRoot {
                mailbox: _,
                roots: _,
            } => {}
            Data::Id { parameters } => {
                if let Some(parameters) = parameters.as_ref() {
                    match id_ext_response(parameters) {
                        Ok(res) => {
                            *self.uid_store.server_id.lock().unwrap() = res;
                        }
                        Err(err) => {
                            log::warn!(
                                "Could not parse ID command response from server. Consider \
                                 turning ID use off. Error was: {err}"
                            );
                        }
                    }
                }
            }
            Data::Vanished {
                earlier,
                known_uids,
            } => {
                if earlier {
                    log::warn!("Got an unexpected VANISHED (EARLIER) response: {known_uids:?}");
                } else {
                    let (MailboxSelection::Select { mailbox_hash, .. }
                    | MailboxSelection::Examine { mailbox_hash, .. }) = self.current_mailbox
                    else {
                        return Ok(());
                    };
                    let mut events = vec![];
                    let mut deleted_hashes = vec![];
                    for deleted_uid in known_uids.iter(UID::MAX) {
                        let Some(seq) = self
                            .msn_index
                            .get(&mailbox_hash)
                            .and_then(|msn_index| msn_index.get(&deleted_uid).cloned())
                        else {
                            continue;
                        };
                        let uid = self
                            .msn_index
                            .get_mut(&mailbox_hash)
                            .and_then(|msn_index| msn_index.expunge(&seq))
                            .expect("UID");
                        assert_eq!(uid, deleted_uid);
                        let Some(deleted_hash) = self
                            .uid_store
                            .uid_index
                            .lock()
                            .unwrap()
                            .remove(&(mailbox_hash, deleted_uid))
                        else {
                            // It was already removed from a different connection.
                            continue;
                        };
                        self.uid_store
                            .hash_index
                            .lock()
                            .unwrap()
                            .remove(&deleted_hash);
                        deleted_hashes.push(deleted_hash);
                        self.uid_store
                            .data_items
                            .lock()
                            .unwrap()
                            .remove(&(mailbox_hash, deleted_uid));
                        events.push((
                            deleted_uid,
                            RefreshEvent {
                                account_hash: self.uid_store.account_hash,
                                mailbox_hash,
                                kind: RefreshEventKind::Remove(deleted_hash),
                            },
                        ));
                    }
                    if let Err(err) = self
                        .uid_store
                        .update(mailbox_hash, &events)
                        .or_else(ignore_not_found)
                    {
                        log::error!(
                            "Could not update cache for mailbox_hash = {mailbox_hash:?} events = \
                             {events:?}: err = {err}",
                        );
                    }
                    {
                        let mailboxes = self.uid_store.mailboxes.lock().await;
                        let mailbox = &mailboxes[&mailbox_hash];
                        let mut counters = mailbox.counters.lock().unwrap();
                        for deleted_hash in deleted_hashes {
                            counters.total.remove(deleted_hash);
                            counters.unseen.remove(deleted_hash);
                        }
                    }
                    if let Some(forward_untagged_responses) = &mut self.forward_untagged_responses {
                        forward_untagged_responses.extend(events.into_iter().map(|(_, ev)| ev));
                    } else {
                        let events = events.into_iter().map(|(_, ev)| ev).collect::<Vec<_>>();
                        if let Ok(bev) = events.try_into() {
                            self.events.push_back(bev);
                        }
                    }
                }
            }
        }
        Ok(())
    }

    pub async fn process_code(&mut self, code: Option<&Code<'_>>, text: &Text<'_>) -> Result<()> {
        if let Some(code) = code {
            match code {
                Code::Alert => {
                    (self.uid_store.event_consumer)(
                        self.uid_store.account_hash,
                        BackendEvent::Notice {
                            description: Cow::Borrowed("Server Alert"),
                            content: Some(Cow::Owned(text.to_string())),
                            level: LogLevel::WARN,
                        },
                    );
                }
                Code::BadCharset { allowed } => {
                    return Err(
                        Error::new("UTF-8 search not supported").set_details(format!(
                            "A search operation failed because the requested charset (UTF-8) is \
                             not supported by this server implementation. Allowed charsets are: \
                             {allowed:?}. Server response was: {text}"
                        )),
                    );
                }
                Code::Capability(c) => {
                    self.uid_store
                        .capabilities
                        .lock()
                        .unwrap()
                        .extend(c.clone().into_iter().map(IntoStatic::into_static));
                }
                Code::Parse => {
                    return Err(Error::new(
                        "A message header could not be parsed by the server's implementation",
                    )
                    .set_details(text.to_string())
                    .set_kind(ErrorKind::ValueError));
                }
                Code::PermanentFlags(flag_perms) => {
                    use imap_types::flag::FlagPerm;

                    let (MailboxSelection::Select {
                        mailbox_hash,
                        latest_response,
                        ..
                    }
                    | MailboxSelection::Examine {
                        mailbox_hash,
                        latest_response,
                        ..
                    }) = &mut self.current_mailbox
                    else {
                        return Ok(());
                    };
                    let mut permanentflags = (Flag::empty(), vec![]);
                    for flag in flag_perms {
                        match flag {
                            FlagPerm::Flag(ImapCodecFlag::Answered) => {
                                permanentflags.0.set(Flag::REPLIED, true);
                            }
                            FlagPerm::Flag(ImapCodecFlag::Deleted) => {
                                permanentflags.0.set(Flag::TRASHED, true);
                            }
                            FlagPerm::Flag(ImapCodecFlag::Draft) => {
                                permanentflags.0.set(Flag::DRAFT, true);
                            }
                            FlagPerm::Flag(ImapCodecFlag::Flagged) => {
                                permanentflags.0.set(Flag::FLAGGED, true);
                            }
                            FlagPerm::Flag(ImapCodecFlag::Seen) => {
                                permanentflags.0.set(Flag::SEEN, true);
                            }
                            FlagPerm::Flag(ImapCodecFlag::Extension(_)) => {}
                            FlagPerm::Flag(ImapCodecFlag::Keyword(atom)) => {
                                permanentflags.1.push(atom.to_string());
                            }
                            FlagPerm::Asterisk => {
                                latest_response.can_create_flags = true;
                            }
                        }
                    }
                    latest_response.permanentflags = Some(permanentflags);
                    let mut mailboxes = self.uid_store.mailboxes.lock().await;
                    let Some(m) = mailboxes.get_mut(mailbox_hash) else {
                        return Ok(());
                    };
                    let mut permissions = m.permissions.lock().unwrap();
                    permissions.set_flags = latest_response
                        .permanentflags
                        .as_ref()
                        .map(|p| p.0 != Flag::empty())
                        .unwrap_or(true);
                }
                Code::ReadOnly => {
                    let (MailboxSelection::Select {
                        mailbox_hash: _,
                        latest_response,
                        ..
                    }
                    | MailboxSelection::Examine {
                        mailbox_hash: _,
                        latest_response,
                        ..
                    }) = &mut self.current_mailbox
                    else {
                        return Ok(());
                    };
                    latest_response.read_only = true;
                }
                Code::ReadWrite => {
                    let (MailboxSelection::Select {
                        mailbox_hash,
                        latest_response,
                        ..
                    }
                    | MailboxSelection::Examine {
                        mailbox_hash,
                        latest_response,
                        ..
                    }) = &mut self.current_mailbox
                    else {
                        return Ok(());
                    };
                    latest_response.read_only = false;
                    let mut mailboxes = self.uid_store.mailboxes.lock().await;
                    let Some(m) = mailboxes.get_mut(mailbox_hash) else {
                        return Ok(());
                    };
                    let mut permissions = m.permissions.lock().unwrap();
                    permissions.create_messages = true;
                    permissions.remove_messages = true;
                    permissions.rename_messages = true;
                    permissions.delete_messages = true;
                }
                Code::TryCreate => {
                    return Err(Error::new("Mailbox does not exist. Try creating it first")
                        .set_details(text.to_string())
                        .set_kind(ErrorKind::NotFound))
                }
                Code::UidNext(uidnext) => {
                    let (MailboxSelection::Select {
                        mailbox_hash: _,
                        latest_response,
                        ..
                    }
                    | MailboxSelection::Examine {
                        mailbox_hash: _,
                        latest_response,
                        ..
                    }) = &mut self.current_mailbox
                    else {
                        return Ok(());
                    };
                    latest_response.uidnext = Some(*uidnext);
                }
                Code::UidValidity(uidvalidity) => {
                    let (MailboxSelection::Select {
                        mailbox_hash,
                        latest_response,
                        ..
                    }
                    | MailboxSelection::Examine {
                        mailbox_hash,
                        latest_response,
                        ..
                    }) = &mut self.current_mailbox
                    else {
                        return Ok(());
                    };
                    latest_response.uidvalidity = Some(*uidvalidity);

                    let select_response = latest_response.clone();
                    let mailbox_hash = *mailbox_hash;
                    if let Err(err) = self
                        .uid_store
                        .update_mailbox(mailbox_hash, &select_response)
                        .or_else(ignore_not_found)
                    {
                        log::error!(
                            "Could not update cache for mailbox_hash = {mailbox_hash:?} err = \
                             {err}",
                        );
                    }
                }
                Code::Unseen(_) => {}
                Code::CompressionActive => {}
                Code::OverQuota => {
                    return Err(Error::new(
                        "Server could not store message because it'd put the target mailbox over \
                         its storage quota",
                    )
                    .set_details(text.to_string()))
                }
                Code::TooBig => {
                    return Err(Error::new(
                        "BUG: Server got a non-synchronizing literal larger than 4096 bytes.",
                    )
                    .set_details(text.to_string())
                    .set_kind(ErrorKind::Bug))
                }
                Code::UnknownCte => {
                    return Err(Error::new(
                        "A Context-Transfer-Encoding value could not be parsed by the server's \
                         implementation",
                    )
                    .set_details(text.to_string())
                    .set_kind(ErrorKind::ValueError))
                }

                Code::AppendUid {
                    uid_validity: _,
                    uid: _,
                } => {}
                Code::CopyUid {
                    uid_validity: _,
                    source: _,
                    destination: _,
                } => {}
                Code::UidNotSticky => {}
                Code::HighestModSeq(modseq) => {
                    let (MailboxSelection::Select {
                        mailbox_hash,
                        latest_response,
                        ..
                    }
                    | MailboxSelection::Examine {
                        mailbox_hash,
                        latest_response,
                        ..
                    }) = &mut self.current_mailbox
                    else {
                        return Ok(());
                    };
                    latest_response.highestmodseq = Some(Ok((*modseq).into()));

                    let select_response = latest_response.clone();
                    let mailbox_hash = *mailbox_hash;
                    if let Err(err) = self
                        .uid_store
                        .update_mailbox(mailbox_hash, &select_response)
                        .or_else(ignore_not_found)
                    {
                        log::error!(
                            "Could not update cache for mailbox_hash = {mailbox_hash:?} err = \
                             {err}",
                        );
                    }
                }
                Code::Modified(sequence_set) => {
                    log::warn!(
                        "Unexpected MODIFIED code (we don't use UNCHANGESINCE): {sequence_set:?}"
                    );
                }
                Code::NoModSeq => {
                    let (MailboxSelection::Select {
                        mailbox_hash,
                        latest_response,
                        ..
                    }
                    | MailboxSelection::Examine {
                        mailbox_hash,
                        latest_response,
                        ..
                    }) = &mut self.current_mailbox
                    else {
                        return Ok(());
                    };
                    latest_response.highestmodseq = Some(Err(()));

                    let select_response = latest_response.clone();
                    let mailbox_hash = *mailbox_hash;
                    if let Err(err) = self
                        .uid_store
                        .update_mailbox(mailbox_hash, &select_response)
                        .or_else(ignore_not_found)
                    {
                        log::error!(
                            "Could not update cache for mailbox_hash = {mailbox_hash:?} err = \
                             {err}",
                        );
                    }
                }
                Code::Closed => {}
                Code::Other(_) => {}
            }
        }

        Ok(())
    }
}

#[derive(Debug)]
pub struct ImapConnection {
    pub id: Cow<'static, str>,
    pub stream: Result<ImapStream>,
    pub state: ImapConnectionState,
}

impl ImapConnection {
    pub fn new(
        server_conf: ImapServerConf,
        id: Cow<'static, str>,
        uid_store: Arc<UIDStore>,
        send_state_changes: bool,
    ) -> Self {
        Self {
            id,
            stream: Err(Error::new("Offline".to_string())),
            state: ImapConnectionState {
                server_conf,
                uid_store,
                msn_index: Default::default(),
                send_state_changes,
                last_search_results: None,
                forward_untagged_responses: None,
                todos: VecDeque::new(),
                events: VecDeque::new(),
                current_mailbox: MailboxSelection::None,
                auth: ImapAuthState::None,
            },
        }
    }

    pub fn connect<'a>(&'a mut self) -> Pin<Box<dyn Future<Output = Result<()>> + Send + 'a>> {
        Box::pin(async move {
            if let (time, ref mut status @ Ok(())) = *self.state.uid_store.is_online.lock().unwrap()
            {
                if SystemTime::now().duration_since(time).unwrap_or_default()
                    >= IMAP_PROTOCOL_TIMEOUT
                {
                    let err = Error::new(format!(
                        "Connection timed out after {} seconds",
                        IMAP_PROTOCOL_TIMEOUT.as_secs()
                    ))
                    .set_kind(ErrorKind::TimedOut);
                    *status = Err(err.clone());
                    self.state.current_mailbox.take();
                    self.stream = Err(err);
                }
            }
            if self.stream.is_ok() {
                let noop = async {
                    let tag = self.send_command(CommandBody::Noop).await?;
                    self.read_response(tag)
                        .await?
                        .chain_err_kind(ErrorKind::None)
                }
                .await;
                match noop {
                    Ok(()) => {
                        return Ok(());
                    }
                    Err(_err) => {
                        imap_log!(
                            trace,
                            self,
                            "connect(): connection is probably dead: {:?}",
                            &_err
                        );
                        self.stream = Err(Error::new("Disconnected")
                            .set_kind(ErrorKind::Network(NetworkErrorKind::ConnectionFailed)));
                    }
                }
            }
            self.state.reset();
            let stream = ImapStream::new(
                &self.state.server_conf,
                self.id.clone(),
                &self.state.uid_store,
                self.state.send_state_changes,
            )
            .await;
            if let Err(err) = stream.as_ref() {
                self.state.uid_store.is_online.lock().unwrap().1 = Err(err.clone());
            } else {
                *self.state.uid_store.is_online.lock().unwrap() = (SystemTime::now(), Ok(()));
            }
            self.stream = Ok(stream?);
            self.read_greeting().await?;
            self.setup_tls().await?;
            let tag = self.send_command(CommandBody::Capability).await?;
            self.read_response(tag)
                .await?
                .chain_err_kind(ErrorKind::None)?;
            let preauth_capabilities = self.state.uid_store.capabilities.lock().unwrap().clone();
            self.authenticate().await?;
            self.state.auth = ImapAuthState::Authed;
            let need_capabilities =
                preauth_capabilities == *self.state.uid_store.capabilities.lock().unwrap();
            if need_capabilities {
                let tag = self.send_command(CommandBody::Capability).await?;
                self.read_response(tag)
                    .await?
                    .chain_err_kind(ErrorKind::None)?;
            }
            let capabilities = self.state.uid_store.capabilities.lock().unwrap().clone();
            if !capabilities.contains(&Capability::Imap4Rev1) {
                return Err(Error::new(format!(
                    "Could not connect to: server is not IMAP4rev1 compliant. Returned \
                     capabilities were: {capabilities:?}",
                ))
                .set_kind(ErrorKind::ProtocolNotSupported));
            }
            match self.stream.as_ref()?.protocol {
                ImapProtocol::IMAP {
                    extension_use:
                        ImapExtensionUse {
                            condstore,
                            deflate,
                            idle: _,
                            oauth2: _,
                            auth_anonymous: _,
                            id: _,
                        },
                } => {
                    if capabilities.contains(&Capability::CondStore)
                        && condstore
                        && self.state.uid_store.keep_offline_cache()
                    {
                        // Upgrade to Condstore
                        let tag = if capabilities.contains(&Capability::Enable) {
                            self.send_command(CommandBody::Enable {
                                capabilities: Vec1::from(CapabilityEnable::CondStore),
                            })
                            .await?
                        } else {
                            self.send_command(CommandBody::Status {
                                mailbox: Mailbox::Inbox,
                                item_names: vec![
                                    StatusDataItemName::UidNext,
                                    StatusDataItemName::UidValidity,
                                    StatusDataItemName::Unseen,
                                    StatusDataItemName::Messages,
                                    StatusDataItemName::HighestModSeq,
                                ]
                                .into(),
                            })
                            .await?
                        };
                        match self.read_response(tag).await? {
                            StatusBody {
                                kind: StatusKind::Ok,
                                ..
                            } => {}
                            other => {
                                log::trace!(
                                    "Could not enable CONDSTORE. Server replied with {other:?}"
                                );
                            }
                        }
                    }
                    if capabilities.contains(&Capability::Compress {
                        algorithm: CompressionAlgorithm::Deflate,
                    }) && deflate
                    {
                        let tag = self
                            .send_command(CommandBody::compress(CompressionAlgorithm::Deflate))
                            .await?;
                        match self.read_response(tag).await? {
                            StatusBody {
                                kind: StatusKind::Ok,
                                ..
                            } => {
                                let ImapStream {
                                    cmd_id,
                                    last_cmd,
                                    id,
                                    inner,
                                    protocol,
                                    timeout,
                                    buffer,
                                } = std::mem::replace(&mut self.stream, Err(Error::new("")))?;
                                let inner = Async::new(inner.into_inner()?.deflate())?;
                                self.stream = Ok(ImapStream {
                                    cmd_id,
                                    last_cmd,
                                    id,
                                    inner,
                                    protocol,
                                    buffer,
                                    timeout,
                                });
                            }
                            other => {
                                log::warn!(
                                    "Could not use COMPRESS=DEFLATE in account `{}`: server \
                                     replied with {other:?}",
                                    self.state.uid_store.account_name,
                                );
                            }
                        }
                    }
                }
                ImapProtocol::ManageSieve => {}
            }
            Ok(())
        })
    }

    pub async fn read_lines(
        &mut self,
        ret: &mut Vec<u8>,
        termination_string: Option<&[u8]>,
    ) -> Result<()> {
        self.stream
            .as_mut()?
            .read_lines(ret, termination_string, false)
            .await?;
        Ok(())
    }

    pub async fn wait_for_continuation_request(&mut self) -> Result<()> {
        self.stream
            .as_mut()?
            .wait_for_continuation_request()
            .await?;
        Ok(())
    }

    pub async fn send_command(&mut self, command: CommandBody<'_>) -> Result<usize> {
        match self.stream.as_mut()?.send_command(command).await {
            Err(err) => {
                self.state.current_mailbox.take();
                self.stream = Err(err.clone());
                Err(err)
            }
            Ok(cmd_id) => {
                *self.state.uid_store.is_online.lock().unwrap() = (SystemTime::now(), Ok(()));
                Ok(cmd_id)
            }
        }
    }

    pub async fn read_greeting(&mut self) -> Result<()> {
        let Self { stream, state, .. } = self;
        match stream.as_mut()?.read_greeting(state).await {
            Err(err) => {
                self.state.current_mailbox.take();
                self.stream = Err(err.clone());
                Err(err)
            }
            Ok(ret) => {
                *state.uid_store.is_online.lock().unwrap() = (SystemTime::now(), Ok(()));
                Ok(ret)
            }
        }
    }

    pub fn read_response<'a>(
        &'a mut self,
        tag: usize,
    ) -> Pin<Box<dyn Future<Output = Result<StatusBody<'static>>> + Send + 'a>> {
        Box::pin(async move {
            let Self { stream, state, .. } = self;
            match stream.as_mut()?.read_response(state, tag).await {
                Err(err) => {
                    self.state.current_mailbox.take();
                    self.stream = Err(err.clone());
                    Err(err)
                }
                Ok(ret) => {
                    *state.uid_store.is_online.lock().unwrap() = (SystemTime::now(), Ok(()));
                    if let Some((mailbox_hash, true)) = state
                        .current_mailbox
                        .mailbox_hash()
                        .map(|h| (h, state.msn_index.entry(*h).or_default().needs_refresh()))
                    {
                        let mailbox_hash = *mailbox_hash;
                        state.todos.push_back(ImapTodo::RefreshMsn { mailbox_hash });
                    }

                    while let Some(todo) = self.state.todos.pop_front() {
                        match todo {
                            ImapTodo::RefreshMsn { mailbox_hash } => {
                                self.create_uid_msn_cache(mailbox_hash).await?;
                            }
                            ImapTodo::Exists {
                                mailbox_hash,
                                exists,
                            } => {
                                if let Some(bev) = self.process_exists(mailbox_hash, exists).await?
                                {
                                    self.state.events.push_back(bev);
                                }
                            }
                        }
                    }
                    let bevs = BackendEvent::flatten(std::mem::take(&mut self.state.events).into());
                    for bev in bevs {
                        self.state.add_backend_event(bev);
                    }
                    Ok(ret)
                }
            }
        })
    }

    pub async fn send_command_raw(&mut self, command: &[u8]) -> Result<usize> {
        match self.stream.as_mut()?.send_command_raw(command).await {
            Err(err) => {
                self.state.current_mailbox.take();
                self.stream = Err(err.clone());
                Err(err)
            }
            Ok(cmd_id) => {
                *self.state.uid_store.is_online.lock().unwrap() = (SystemTime::now(), Ok(()));
                Ok(cmd_id)
            }
        }
    }

    pub async fn send_raw(&mut self, raw: &[u8]) -> Result<()> {
        if let Err(err) = self.stream.as_mut()?.send_raw(raw).await {
            self.state.current_mailbox.take();
            self.stream = Err(err.clone());
            Err(err)
        } else {
            Ok(())
        }
    }

    pub async fn setup_tls(&mut self) -> Result<()> {
        if self.state.server_conf.use_tls && self.state.server_conf.use_starttls {
            let hostname = self
                .state
                .server_conf
                .hostname
                .value_with_timeout(
                    self.state
                        .server_conf
                        .timeout
                        .unwrap_or(Duration::from_millis(100)),
                )
                .await?;

            let has_starttls = self
                .state
                .uid_store
                .capabilities
                .lock()
                .unwrap()
                .contains(&Capability::StartTls);
            if !has_starttls {
                return Err(Error::new(format!(
                    "Could not initiate STARTTLS negotiation with {hostname}: it does not report \
                     the STARTTLS capability"
                )));
            }
            if self.state.send_state_changes {
                (self.state.uid_store.event_consumer)(
                    self.state.uid_store.account_hash,
                    BackendEvent::AccountStateChange {
                        message: "Establishing TLS connection.".into(),
                    },
                );
            }
            let mut connector = TlsConnector::builder();
            if self.state.server_conf.danger_accept_invalid_certs {
                connector.danger_accept_invalid_certs(true);
            }
            let connector = connector
                .build()
                .chain_err_kind(ErrorKind::Network(NetworkErrorKind::InvalidTLSConnection))?;

            let ImapStream {
                mut cmd_id,
                last_cmd,
                id,
                inner: mut socket,
                protocol,
                timeout,
                buffer,
            } = std::mem::replace(&mut self.stream, Err(Error::new("")))?;
            let err_fn = || {
                if self.state.server_conf.port == 993 {
                    "STARTTLS failed. Server port is set to 993, which normally uses TLS. Maybe \
                     try disabling use_starttls."
                } else {
                    "STARTTLS failed. Is the connection already encrypted?"
                }
            };
            let mut buf = vec![0; Connection::IO_BUF_SIZE];
            match self.state.server_conf.protocol {
                ImapProtocol::IMAP { .. } => socket
                    .write_all(b"M1 STARTTLS\r\n")
                    .await
                    .chain_err_summary(err_fn)?,
                ImapProtocol::ManageSieve => {
                    socket.read(&mut buf).await.chain_err_summary(err_fn)?;
                    socket
                        .write_all(b"STARTTLS\r\n")
                        .await
                        .chain_err_summary(err_fn)?;
                }
            }
            socket.flush().await.chain_err_summary(err_fn)?;
            cmd_id += 1;
            let mut response = Vec::with_capacity(1024);
            let mut broken = false;
            let now = Instant::now();

            while now.elapsed().as_secs() < 3 {
                let len = socket.read(&mut buf).await.chain_err_summary(err_fn)?;
                response.extend_from_slice(&buf[0..len]);
                match self.state.server_conf.protocol {
                    ImapProtocol::IMAP { .. } => {
                        if response.starts_with(b"* OK ") && response.find(b"\r\n").is_some() {
                            if let Some(pos) = response.find(b"\r\n") {
                                response.drain(0..pos + 2);
                            }
                        }
                    }
                    ImapProtocol::ManageSieve => {
                        if response.starts_with(b"OK ") && response.find(b"\r\n").is_some() {
                            response.clear();
                            broken = true;
                            break;
                        }
                    }
                }
                if response.starts_with(b"M1 OK") {
                    broken = true;
                    break;
                }
            }
            if !broken {
                return Err(Error::new(format!(
                    "Could not initiate STARTTLS negotiation with {hostname}."
                )));
            }
            if self.state.send_state_changes {
                (self.state.uid_store.event_consumer)(
                    self.state.uid_store.account_hash,
                    BackendEvent::AccountStateChange {
                        message: "Established TLS connection.".into(),
                    },
                );
            }
            {
                let path = Arc::new(hostname.to_string());
                let conn = smol::unblock({
                    let socket = socket.into_inner()?;
                    let path = Arc::clone(&path);
                    move || {
                        let conn_result = connector.connect(&path, socket);
                        if let Err(native_tls::HandshakeError::WouldBlock(midhandshake_stream)) =
                            conn_result
                        {
                            let mut midhandshake_stream = Some(midhandshake_stream);
                            loop {
                                match midhandshake_stream.take().unwrap().handshake() {
                                    Ok(r) => {
                                        return Ok(r);
                                    }
                                    Err(native_tls::HandshakeError::WouldBlock(stream)) => {
                                        midhandshake_stream = Some(stream);
                                    }
                                    Err(err) => {
                                        return Err(Error::from(err).set_kind(ErrorKind::Network(
                                            NetworkErrorKind::InvalidTLSConnection,
                                        )));
                                    }
                                }
                            }
                        }
                        conn_result.chain_err_kind(ErrorKind::Network(
                            NetworkErrorKind::InvalidTLSConnection,
                        ))
                    }
                })
                .await
                .chain_err_summary(|| format!("Could not initiate TLS negotiation to {path}."))?;
                let inner = Async::new(Connection::new_tls(conn))
                    .chain_err_summary(|| format!("{path} connection failed."))
                    .chain_err_kind(ErrorKind::External)?;
                self.stream = Ok(ImapStream {
                    cmd_id,
                    last_cmd,
                    id,
                    inner,
                    protocol,
                    buffer,
                    timeout,
                });
            }
        }
        Ok(())
    }

    pub async fn select_mailbox(
        &mut self,
        mailbox_hash: MailboxHash,
        force: bool,
    ) -> Result<SelectResponse> {
        if let (
            true,
            MailboxSelection::Select {
                mailbox_hash: _,
                latest_response,
                ..
            },
        ) = (!force, self.state.current_mailbox.is(&mailbox_hash))
        {
            return Ok(latest_response.clone());
        }
        let (imap_path, no_select, permissions) = {
            let m = &self.state.uid_store.mailboxes.lock().await[&mailbox_hash];
            (
                m.imap_path().to_string(),
                m.no_select,
                m.permissions.clone(),
            )
        };
        if no_select {
            return Err(Error::new(format!(
                "Trying to select a \\NoSelect mailbox: {}",
                imap_path
            ))
            .set_kind(ErrorKind::Bug));
        }
        self.state.current_mailbox = MailboxSelection::Select {
            mailbox_hash,
            latest_response: SelectResponse::empty(),
            finished: false,
        };
        let tag = self
            .send_command(CommandBody::select(imap_path.as_str())?)
            .await?;
        if let Err(err) = self
            .read_response(tag)
            .await?
            .chain_err_kind(ErrorKind::None)
        {
            self.state.current_mailbox.take();
            return Err(err);
        }

        let MailboxSelection::Select {
            mailbox_hash: _,
            latest_response,
            finished,
        } = &mut self.state.current_mailbox
        else {
            return Ok(Default::default());
        };
        *finished = true;
        {
            let mut permissions = permissions.lock().unwrap();
            permissions.create_messages = !latest_response.read_only;
            permissions.remove_messages = !latest_response.read_only;
            permissions.set_flags = latest_response
                .permanentflags
                .as_ref()
                .map(|p| p.0 != Flag::empty())
                .unwrap_or(true);
            permissions.rename_messages = !latest_response.read_only;
            permissions.delete_messages = !latest_response.read_only;
        }
        Ok(latest_response.clone())
    }

    pub async fn examine_mailbox(
        &mut self,
        mailbox_hash: MailboxHash,
        force: bool,
    ) -> Result<SelectResponse> {
        if let (
            true,
            MailboxSelection::Examine {
                mailbox_hash: _,
                latest_response,
                ..
            }
            | MailboxSelection::Select {
                mailbox_hash: _,
                latest_response,
                ..
            },
        ) = (!force, self.state.current_mailbox.is(&mailbox_hash))
        {
            return Ok(latest_response.clone());
        }
        let (imap_path, no_select) = {
            let m = &self.state.uid_store.mailboxes.lock().await[&mailbox_hash];
            (m.imap_path().to_string(), m.no_select)
        };
        if no_select {
            return Err(Error::new(format!(
                "Trying to examine a \\NoSelect mailbox: {}",
                imap_path
            ))
            .set_kind(ErrorKind::Bug));
        }
        self.state.current_mailbox = MailboxSelection::Examine {
            mailbox_hash,
            latest_response: SelectResponse::empty(),
            finished: false,
        };
        let tag = self
            .send_command(CommandBody::examine(imap_path.as_str())?)
            .await?;
        if let Err(err) = self
            .read_response(tag)
            .await?
            .chain_err_kind(ErrorKind::None)
        {
            self.state.current_mailbox.take();
            return Err(err);
        }
        let MailboxSelection::Examine {
            mailbox_hash: _,
            latest_response,
            finished,
        } = &mut self.state.current_mailbox
        else {
            return Ok(Default::default());
        };
        *finished = true;
        Ok(latest_response.clone())
    }

    pub async fn unselect(&mut self) -> Result<()> {
        match self.state.current_mailbox.take() {
            MailboxSelection::Examine { .. } | MailboxSelection::Select { .. } => {
                if self
                    .state
                    .uid_store
                    .capabilities
                    .lock()
                    .unwrap()
                    .contains(&Capability::Unselect)
                {
                    let tag = self.send_command(CommandBody::Unselect).await?;
                    self.read_response(tag)
                        .await?
                        .chain_err_kind(ErrorKind::None)?;
                } else {
                    /* `RFC3691 - UNSELECT Command` states: "[..] IMAP4 provides this
                     * functionality (via a SELECT command with a nonexistent mailbox name or
                     * reselecting the same mailbox with EXAMINE command)[..]
                     */
                    let mut nonexistent = "blurdybloop".to_string();
                    {
                        let mailboxes = self.state.uid_store.mailboxes.lock().await;
                        while mailboxes.values().any(|m| m.imap_path() == nonexistent) {
                            nonexistent.push('p');
                        }
                    }
                    let tag = self.send_command(CommandBody::select(nonexistent)?).await?;
                    _ = self.read_response(tag).await?
                }
            }
            MailboxSelection::None => {}
        }
        Ok(())
    }

    pub async fn create_uid_msn_cache(
        &mut self,
        mailbox_hash: MailboxHash,
    ) -> Result<std::collections::BTreeSet<UID>> {
        self.examine_mailbox(mailbox_hash, false).await?;
        let tag = self
            .send_command(CommandBody::search(
                None,
                SearchKey::SequenceSet(SequenceSet::from(..)).into(),
                true,
            ))
            .await?;
        self.read_response(tag)
            .await?
            .chain_err_kind(ErrorKind::None)?;
        let (numbers, _modseq) = self.state.last_search_results.take().unwrap_or_default();
        let msn_index = self.state.msn_index.entry(mailbox_hash).or_default();
        Ok(msn_index.recreate_from_search_results(numbers))
    }

    pub async fn authenticate(&mut self) -> Result<()> {
        if !matches!(self.state.auth, ImapAuthState::None) {
            return Ok(());
        }
        let hostname = self
            .state
            .server_conf
            .hostname
            .value_with_timeout(
                self.state
                    .server_conf
                    .timeout
                    .unwrap_or(Duration::from_millis(100)),
            )
            .await?;
        match self.state.server_conf.protocol {
            ImapProtocol::ManageSieve => {
                let username = self
                    .state
                    .server_conf
                    .username
                    .value_with_timeout(
                        self.state
                            .server_conf
                            .timeout
                            .unwrap_or(Duration::from_millis(100)),
                    )
                    .await?;
                let password = self
                    .state
                    .server_conf
                    .password
                    .value_with_timeout(
                        self.state
                            .server_conf
                            .timeout
                            .unwrap_or(Duration::from_millis(100)),
                    )
                    .await?;
                let credentials = format!("\0{username}\0{password}");
                self.send_command_raw(
                    format!(
                        "AUTHENTICATE \"PLAIN\" \"{}\"",
                        base64.encode(credentials.as_bytes())
                    )
                    .as_bytes(),
                )
                .await?;
                let mut response = Vec::new();
                self.stream
                    .as_mut()?
                    .read_lines(&mut response, None, false)
                    .await?;
                if !response.starts_with(b"OK") {
                    return Err(Error::new(format!(
                        "Could not connect to managasieve server {hostname}: server replied to \
                         AUTHENTICATE PLAIN with: {}",
                        String::from_utf8_lossy(&response)
                    ))
                    .set_kind(ErrorKind::Authentication));
                }
                Ok(())
            }
            ImapProtocol::IMAP {
                extension_use:
                    ImapExtensionUse {
                        auth_anonymous,
                        oauth2,
                        ..
                    },
            } => {
                let mut response = Vec::new();
                let capabilities = self.state.uid_store.capabilities.lock().unwrap().clone();
                let has_sasl_ir: bool = capabilities.contains(&Capability::SaslIr);
                if self.state.send_state_changes {
                    (self.state.uid_store.event_consumer)(
                        self.state.uid_store.account_hash,
                        BackendEvent::AccountStateChange {
                            message: "Attempting authentication.".into(),
                        },
                    );
                }

                if oauth2 {
                    let is_xoauth2 =
                        if capabilities.contains(&Capability::Auth(AuthMechanism::OAuthBearer)) {
                            false
                        } else if capabilities.contains(&Capability::Auth(AuthMechanism::XOAuth2)) {
                            true
                        } else {
                            return Err(Error::new(format!(
                                "Could not connect to {hostname}: OAUTH2 is enabled but server \
                                 did not return AUTH=OAUTHBEARER or AUTH=XOAUTH2 capability. \
                                 Returned capabilities were: {}",
                                capabilities
                                    .iter()
                                    .map(|capability| capability.to_string())
                                    .collect::<Vec<String>>()
                                    .join(" ")
                            ))
                            .set_kind(ErrorKind::Authentication));
                        };
                    if !self.state.server_conf.use_tls {
                        return Err(Error::new(format!(
                            "Cannot authenticate to {hostname} with {}: it is not encrypted with \
                             TLS which is required",
                            if is_xoauth2 {
                                "AUTH=XOAUTH2"
                            } else {
                                "AUTH=OAUTHBEARER"
                            }
                        ))
                        .set_kind(ErrorKind::Configuration));
                    }
                    let port = self.state.server_conf.port;
                    let username = self
                        .state
                        .server_conf
                        .username
                        .value_with_timeout(
                            self.state
                                .server_conf
                                .timeout
                                .unwrap_or(Duration::from_millis(100)),
                        )
                        .await?;
                    let password = self
                        .state
                        .server_conf
                        .password
                        .value_with_timeout(
                            self.state
                                .server_conf
                                .timeout
                                .unwrap_or(Duration::from_millis(100)),
                        )
                        .await?;
                    // Check if user supplied a base64-encoded oauth2 string instead of the raw token
                    // and recover if possible
                    let password = if let Some(decoded) = base64
                        .decode(&password)
                        .ok()
                        .and_then(|b| String::from_utf8(b).ok())
                    {
                        if is_xoauth2 {
                            decoded
                                .strip_prefix(&format!("user={username}\x01auth=Bearer "))
                                .and_then(|v| v.strip_suffix("\x01\x01"))
                                .map(|v| v.to_string())
                                .unwrap_or_else(|| password)
                        } else {
                            decoded
                                .strip_prefix(&format!(
                                    "n,a={username},\x01host={hostname}\x01port={port}\\
                                     x01auth=Bearer "
                                ))
                                .and_then(|v| v.strip_suffix("\x01\x01"))
                                .map(|v| v.to_string())
                                .unwrap_or_else(|| password)
                        }
                    } else {
                        password
                    };
                    let (mechanism, secret) = if is_xoauth2 {
                        // user=someuser@example.com^Aauth=Bearer ya29.vF9dft4qmTc2Nvb3RlckBhdHRhdmlzdGEuY29tCg^A^A
                        (
                            AuthMechanism::XOAuth2,
                            format!("user={username}\x01auth=Bearer {password}\x01\x01",)
                                .into_bytes(),
                        )
                    } else {
                        // n,a=user@example.com,^Ahost=server.example.com^Aport=143^Aauth=Bearer vF9dft4qmTc2Nvb3RlckBhbHRhdmlzdGEuY29tCg==^A^A
                        #[rustfmt::skip]
                        let auth_string = format!(
                            "n,a={username},\x01host={hostname}\x01port={port}\x01auth=Bearer {password}\x01\x01",
                        );
                        (AuthMechanism::OAuthBearer, auth_string.into_bytes())
                    };
                    let cmd_id = if has_sasl_ir {
                        self.send_command(CommandBody::authenticate_with_ir(mechanism, &secret))
                            .await?
                    } else {
                        let cmd_id = self
                            .send_command(CommandBody::authenticate(mechanism))
                            .await?;
                        self.wait_for_continuation_request().await?;
                        self.send_raw(base64.encode(&secret).as_bytes()).await?;
                        cmd_id
                    };
                    let tag_start = format!("M{cmd_id} ");
                    loop {
                        let mut line_response = Vec::new();
                        // Server will respond with a base64 literal on failure, so read response
                        // directly instead of using read_response
                        self.stream
                            .as_mut()?
                            .read_lines(&mut line_response, None, false)
                            .await?;
                        if line_response
                            .split_rn()
                            .into_iter()
                            .any(|l| l.starts_with(tag_start.as_bytes()) || l.starts_with(b"+ "))
                        {
                            response.extend(line_response);
                            // Final response line.
                            break;
                        }
                        response.extend(line_response);
                    }

                    let tag_ok_start = format!("M{cmd_id} OK");
                    if !response
                        .split_rn()
                        .into_iter()
                        .any(|l| l.starts_with(tag_ok_start.as_bytes()))
                    {
                        let failure_response = if let Some(l) = response
                            .split_rn()
                            .into_iter()
                            .find_map(|l| l.strip_prefix(b"+ "))
                        {
                            base64
                                .decode(l)
                                .ok()
                                .map(|b| String::from_utf8_lossy(&b).into_owned())
                                .unwrap_or_else(|| String::from_utf8_lossy(&response).into_owned())
                        } else {
                            String::from_utf8_lossy(&response).into_owned()
                        };
                        // Cancel AUTHENTICATE
                        if is_xoauth2 {
                            self.send_raw(b"").await?;
                        } else {
                            self.send_raw(b"*").await?;
                        }
                        return Err(Error::new(format!(
                            "Cannot authenticate to {hostname} with {}",
                            if is_xoauth2 {
                                "AUTH=XOAUTH2"
                            } else {
                                "AUTH=OAUTHBEARER"
                            }
                        ))
                        .set_details(format!("Server_replied with {failure_response}"))
                        .set_kind(ErrorKind::Authentication));
                    }
                } else if auth_anonymous {
                    if !capabilities.contains(&Capability::Auth(AuthMechanism::from(
                        Atom::try_from("ANONYMOUS").expect("atom"),
                    ))) {
                        return Err(Error::new(format!(
                            "Could not connect to {hostname}: AUTH=ANONYMOUS is enabled but \
                             server did not return AUTH=ANONYMOUS capability. Returned \
                             capabilities were: {}",
                            capabilities
                                .iter()
                                .map(|capability| capability.to_string())
                                .collect::<Vec<String>>()
                                .join(" ")
                        ))
                        .set_kind(ErrorKind::Authentication));
                    }
                    let tag = self
                        .send_command(CommandBody::authenticate(AuthMechanism::from(
                            Atom::try_from("ANONYMOUS").expect("atom"),
                        )))
                        .await?;
                    match self.read_response(tag).await? {
                        StatusBody {
                            kind: StatusKind::Ok,
                            ..
                        } => {}
                        other => {
                            return Err(Error::new(format!(
                                "Cannot authenticate to {hostname} with AUTH=ANONYMOUS",
                            ))
                            .set_details(format!("Server replied with {other:?}"))
                            .set_kind(ErrorKind::Authentication));
                        }
                    }
                } else if capabilities.contains(&Capability::Auth(AuthMechanism::Plain)) {
                    let username = self
                        .state
                        .server_conf
                        .username
                        .value_with_timeout(
                            self.state
                                .server_conf
                                .timeout
                                .unwrap_or(Duration::from_millis(100)),
                        )
                        .await?;
                    let password = self
                        .state
                        .server_conf
                        .password
                        .value_with_timeout(
                            self.state
                                .server_conf
                                .timeout
                                .unwrap_or(Duration::from_millis(100)),
                        )
                        .await?;
                    let credentials = format!("\0{username}\0{password}");
                    let tag = if has_sasl_ir {
                        self.send_command(CommandBody::authenticate_with_ir(
                            AuthMechanism::Plain,
                            credentials.as_bytes(),
                        ))
                        .await?
                    } else {
                        let tag = self
                            .send_command(CommandBody::authenticate(AuthMechanism::Plain))
                            .await?;
                        self.wait_for_continuation_request().await?;
                        self.send_raw(base64.encode(credentials).as_bytes()).await?;
                        tag
                    };
                    match self.read_response(tag).await? {
                        StatusBody {
                            kind: StatusKind::Ok,
                            ..
                        } => {}
                        other => {
                            return Err(Error::new(format!(
                                "Cannot authenticate to {hostname} with AUTH=PLAIN",
                            ))
                            .set_details(format!("Server replied with {other:?}"))
                            .set_kind(ErrorKind::Authentication));
                        }
                    }
                } else {
                    // Fallback to LOGIN
                    if capabilities.contains(&Capability::LoginDisabled) {
                        return Err(Error::new(format!(
                            "Could not connect to {hostname}: server does not accept the LOGIN \
                             command",
                        ))
                        .set_details(format!(
                            "Server has the capability LOGINDISABLED set. Returned capabilities \
                             were: {}",
                            capabilities
                                .iter()
                                .map(|capability| capability.to_string())
                                .collect::<Vec<String>>()
                                .join(" ")
                        ))
                        .set_kind(ErrorKind::Configuration));
                    }
                    let username = self
                        .state
                        .server_conf
                        .username
                        .value_with_timeout(
                            self.state
                                .server_conf
                                .timeout
                                .unwrap_or(Duration::from_millis(100)),
                        )
                        .await?;
                    let password = self
                        .state
                        .server_conf
                        .password
                        .value_with_timeout(
                            self.state
                                .server_conf
                                .timeout
                                .unwrap_or(Duration::from_millis(100)),
                        )
                        .await?;
                    let username =
                        AString::try_from(username.as_str()).chain_err_kind(ErrorKind::Bug)?;
                    let password =
                        AString::try_from(password.as_str()).chain_err_kind(ErrorKind::Bug)?;

                    let tag = self
                        .send_command(CommandBody::Login {
                            username,
                            password: Secret::new(password),
                        })
                        .await?;
                    match self.read_response(tag).await? {
                        StatusBody {
                            kind: StatusKind::Ok,
                            ..
                        } => {}
                        other => {
                            return Err(Error::new(format!(
                                "Cannot authenticate to {hostname} with LOGIN",
                            ))
                            .set_details(format!("Server replied with {other:?}"))
                            .set_kind(ErrorKind::Authentication));
                        }
                    }
                }
                if self.state.send_state_changes {
                    (self.state.uid_store.event_consumer)(
                        self.state.uid_store.account_hash,
                        BackendEvent::AccountStateChange {
                            message: "Authenticated.".into(),
                        },
                    );
                }
                if matches!(
                    self.state.server_conf.protocol,
                    ImapProtocol::IMAP {
                        extension_use: ImapExtensionUse { id: true, .. },
                        ..
                    }
                ) {
                    let has_id = self
                        .state
                        .uid_store
                        .capabilities
                        .lock()
                        .unwrap()
                        .contains(&Capability::Id);
                    if has_id {
                        let tag = self
                            .send_command(CommandBody::Id {
                                parameters: Some(vec![
                                    (
                                        Literal::unvalidated(b"name").into(),
                                        NString(option_env!("CARGO_PKG_NAME").map(|v| {
                                            Literal::unvalidated(
                                                v.trim_at_boundary(30).as_bytes().to_vec(),
                                            )
                                            .into()
                                        })),
                                    ),
                                    (
                                        Literal::unvalidated(b"version").into(),
                                        NString(option_env!("CARGO_PKG_VERSION").map(|v| {
                                            Literal::unvalidated(
                                                v.trim_at_boundary(30).as_bytes().to_vec(),
                                            )
                                            .into()
                                        })),
                                    ),
                                    (
                                        Literal::unvalidated(b"vendor").into(),
                                        NString(option_env!("CARGO_PKG_HOMEPAGE").map(|v| {
                                            Literal::unvalidated(
                                                v.trim_at_boundary(30).as_bytes().to_vec(),
                                            )
                                            .into()
                                        })),
                                    ),
                                    (
                                        Literal::unvalidated(b"support-url").into(),
                                        NString(option_env!("CARGO_PKG_REPOSITORY").map(|v| {
                                            Literal::unvalidated(
                                                v.trim_at_boundary(30).as_bytes().to_vec(),
                                            )
                                            .into()
                                        })),
                                    ),
                                ]),
                            })
                            .await?;
                        _ = self.read_response(tag).await?;
                    }
                }
                Ok(())
            }
        }
    }
}

pub struct ImapBlockingConnection {
    buf: Vec<u8>,
    result: Vec<u8>,
    pub conn: ImapConnection,
    err: Option<Error>,
}

impl From<ImapConnection> for ImapBlockingConnection {
    fn from(conn: ImapConnection) -> Self {
        Self {
            buf: vec![0; Connection::IO_BUF_SIZE],
            conn,
            result: Vec::with_capacity(8 * 1024),
            err: None,
        }
    }
}

impl ImapBlockingConnection {
    pub fn into_conn(self) -> ImapConnection {
        self.conn
    }

    pub fn err(&self) -> Option<&Error> {
        self.err.as_ref()
    }

    /// Returns a future for read lines (including CRLF)
    ///
    /// The return value is `None` if connection has dropped.
    pub fn read_lines(&mut self) -> impl Future<Output = Option<Vec<u8>>> + '_ {
        let mut break_flag = false;
        let mut prev_failure = None;
        async move {
            if self.conn.stream.is_err() {
                return None;
            }
            loop {
                if let Some(y) = read(self, &mut break_flag, &mut prev_failure).await {
                    return Some(y);
                }
                if break_flag {
                    return None;
                }
            }
        }
    }
}

async fn read(
    conn: &mut ImapBlockingConnection,
    break_flag: &mut bool,
    prev_failure: &mut Option<SystemTime>,
) -> Option<Vec<u8>> {
    let ImapBlockingConnection {
        ref mut result,
        ref mut conn,
        ref mut buf,
        ref mut err,
    } = conn;

    if result.split_rn().next().is_some() {
        let mut retval = vec![];
        while let Some(line) = result.split_rn().next() {
            let len = line.len();
            retval.extend(line);
            result.drain(0..len);
        }
        return Some(retval);
    }
    match conn.stream.as_mut().unwrap().inner.read(buf).await {
        Ok(0) => {
            *break_flag = true;
        }
        Ok(b) => {
            result.extend_from_slice(&buf[0..b]);
            *break_flag = false;
            *prev_failure = None;
        }
        Err(_err) => {
            *err = Some(Into::<Error>::into(_err));
            *break_flag = true;
            *prev_failure = Some(SystemTime::now());
        }
    }
    None
}

/// Async methods counterparts of the [`MailBackend`](crate::backends::MailBackend) crate.
/// Direct use should minimise cloning, locks and delay compared to using
/// `MailBackend` methods.
impl ImapConnection {
    pub async fn refresh(&mut self, mailbox_hash: MailboxHash) -> Result<()> {
        let mailbox = timeout_fn(
            self.state.uid_store.timeout,
            self.state.uid_store.mailboxes.lock(),
        )
        .await?
        .get(&mailbox_hash)
        .cloned()
        .unwrap();
        if let Some(ev) = crate::imap::watch::examine_updates(mailbox, self).await? {
            self.state.add_backend_event(ev);
        }
        Ok(())
    }

    pub async fn is_online(&mut self) -> Result<()> {
        imap_log!(trace, self, "is_online");
        match timeout_fn(self.state.uid_store.timeout, self.connect()).await {
            Ok(Ok(())) => Ok(()),
            Err(err) | Ok(Err(err)) => {
                self.state.current_mailbox.take();
                self.stream = Err(err.clone());
                timeout_fn(self.state.uid_store.timeout, self.connect()).await?
            }
        }
    }

    pub async fn save(
        &mut self,
        bytes: Vec<u8>,
        mailbox_hash: MailboxHash,
        flags: Option<(Flag, Vec<String>)>,
    ) -> Result<()> {
        self.select_mailbox(mailbox_hash, true).await?;
        let path = {
            let mailboxes = self.state.uid_store.mailboxes.lock().await;

            let mailbox = mailboxes.get(&mailbox_hash).ok_or_else(|| {
                Error::new(format!("Mailbox with hash {mailbox_hash} not found."))
            })?;
            if !mailbox.permissions.lock().unwrap().create_messages {
                return Err(Error::new(format!(
                    "You are not allowed to create messages in mailbox {}",
                    mailbox.path()
                )));
            }

            mailbox.imap_path().to_string()
        };
        let flags = if let Some((flags, tags)) = &flags {
            let mut flags: Vec<ImapCodecFlag<'_>> = (*flags).into();
            for tag in tags {
                flags.push(ImapCodecFlag::try_from(tag.as_str()).map_err(|err| {
                    Error::new(format!(
                        "Could not convert tag {tag:?} into an IMAP keyword",
                    ))
                    .set_source(Some(Box::new(err)))
                    .set_kind(ErrorKind::ValueError)
                })?);
            }
            flags
        } else {
            vec![]
        };
        let data = {
            let capabilities = self.state.uid_store.capabilities.lock().unwrap();
            let has_literal_plus: bool = capabilities.contains(&Capability::LiteralPlus);
            let has_literal_minus: bool = capabilities.contains(&Capability::LiteralMinus);
            drop(capabilities);
            if has_literal_plus || (has_literal_minus && bytes.len() <= 4096) {
                Literal::try_from(bytes)?.into_non_sync()
            } else {
                Literal::try_from(bytes)?
            }
        };
        let tag = self
            .send_command(CommandBody::append(path.clone(), flags, None, data)?)
            .await?;
        self.read_response(tag)
            .await?
            .chain_err_summary(|| format!("Could not save message to {path}"))
            .chain_err_kind(ErrorKind::None)?;
        Ok(())
    }

    pub async fn search(
        &mut self,
        query: Query,
        mailbox_hash: Option<MailboxHash>,
    ) -> Result<Vec<EnvelopeHash>> {
        let Some(mailbox_hash) = mailbox_hash else {
            return Err(Error::new(
                "Cannot search without specifying mailbox on IMAP",
            ));
        };
        let query_str = query.to_imap_search();

        self.examine_mailbox(mailbox_hash, false).await?;
        let tag = self
            .send_command_raw(format!("UID SEARCH CHARSET UTF-8 {}", query_str.trim()).as_bytes())
            .await?;
        self.read_response(tag)
            .await?
            .chain_err_kind(ErrorKind::None)?;

        let (numbers, _modseq) = self.state.last_search_results.take().unwrap_or_default();
        let results = {
            let mailboxes = self.state.uid_store.mailboxes.lock().await;
            let mailbox = &mailboxes[&mailbox_hash];

            numbers
                .into_iter()
                .map(|uid| generate_envelope_hash(mailbox.imap_path(), &uid))
                .collect()
        };
        Ok(results)
    }
}
