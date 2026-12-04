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
    collections::HashMap,
    convert::TryFrom as _,
    fmt::Write as _,
    future::Future,
    num::Saturating,
    pin::Pin,
    str::FromStr as _,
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
    imap_types::{
        auth::AuthMechanism,
        command::{Command, CommandBody},
        core::{AString, Atom, Literal, LiteralMode, Tag, Vec1},
        extensions::{compress::CompressionAlgorithm, enable::CapabilityEnable},
        flag::Flag as ImapCodecFlag,
        mailbox::Mailbox,
        search::SearchKey,
        secret::Secret,
        sequence::SequenceSet,
        status::StatusDataItemName,
    },
    CommandCodec,
};
use indexmap::IndexSet;
use native_tls::TlsConnector;
use smol::Async;

use crate::{
    backends::{
        prelude::{EnvelopeHash, Flag, Query},
        BackendEvent, BackendMailbox as _, MailboxHash, RefreshEvent,
    },
    email::parser::BytesExt as _,
    error::*,
    imap::{
        protocol_parser::{
            self, id_ext::id_ext_response, ImapLineSplit as _, ImapResponse, RequiredResponses,
            SelectResponse,
        },
        search::ToImapSearch as _,
        Capabilities, ImapServerConf, UIDStore, UID,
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
pub enum SyncPolicy {
    None,
    /// RFC4549 `Synch Ops for Disconnected IMAP4 Clients` <https://tools.ietf.org/html/rfc4549>
    Basic,
    /// RFC7162 `IMAP Extensions: Quick Flag Changes Resynchronization
    /// (CONDSTORE) and Quick Mailbox Resynchronization (QRESYNC)`
    Condstore,
    CondstoreQresync,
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
    },
    Examine {
        mailbox_hash: MailboxHash,
        latest_response: SelectResponse,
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
    pub current_mailbox: MailboxSelection,
    pub timeout: Option<Duration>,
    pub preauthed: bool,
}

impl ImapStream {
    /// Connects and sets up TLS if necessary, but does not perform authentication.
    pub async fn new(
        server_conf: &ImapServerConf,
        id: Cow<'static, str>,
        uid_store: &UIDStore,
        send_state_changes: bool,
    ) -> Result<(Capabilities, Self)> {
        let hostname = server_conf
            .hostname
            .value_with_timeout(server_conf.timeout.unwrap_or(Duration::from_millis(100)))
            .await?;

        let inner = if server_conf.use_tls {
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

            let mut socket = Async::new({
                let addr = (hostname.clone(), server_conf.port);
                let timeout = server_conf.timeout;
                let conn = Connection::new_tcp(
                    smol::unblock(move || tcp_stream_connect(addr, timeout)).await?,
                );
                conn.trace(server_conf.trace)
                    .with_id(format!("imap-{}", uid_store.account_name))
            })?;
            if server_conf.use_starttls {
                let err_fn = || {
                    if server_conf.port == 993 {
                        "STARTTLS failed. Server port is set to 993, which normally uses TLS. \
                         Maybe try disabling use_starttls."
                    } else {
                        "STARTTLS failed. Is the connection already encrypted?"
                    }
                };
                let mut buf = vec![0; Connection::IO_BUF_SIZE];
                match server_conf.protocol {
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
                let mut response = Vec::with_capacity(1024);
                let mut broken = false;
                let now = Instant::now();

                while now.elapsed().as_secs() < 3 {
                    let len = socket.read(&mut buf).await.chain_err_summary(err_fn)?;
                    response.extend_from_slice(&buf[0..len]);
                    match server_conf.protocol {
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
                        "Could not initiate STARTTLS negotiation to {hostname}."
                    )));
                }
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
        let mut res = Vec::with_capacity(8 * 1024);
        let mut ret = Self {
            cmd_id: Saturating(1),
            last_cmd: String::with_capacity(128),
            id,
            inner,
            protocol: server_conf.protocol,
            current_mailbox: MailboxSelection::None,
            timeout: server_conf.timeout,
            preauthed: false,
        };
        if matches!(server_conf.protocol, ImapProtocol::ManageSieve) {
            ret.read_response(&mut res).await?;
            if !res.split_rn().into_iter().any(|l| l.starts_with(b"OK")) {
                return Err(Error::new(format!(
                    "Could not connect to ManageSieve server {hostname}"
                ))
                .set_details(format!(
                    "Server did not reply with `OK`, it replied with: {:?}",
                    String::from_utf8_lossy(&res)
                )));
            }
            let capabilities = res
                .split_rn()
                .filter(|l| !l.starts_with(b"OK"))
                .map(|v| v.to_vec().into_boxed_slice())
                .collect();
            return Ok((capabilities, ret));
        }

        if send_state_changes {
            (uid_store.event_consumer)(
                uid_store.account_hash,
                BackendEvent::AccountStateChange {
                    message: "Negotiating server capabilities.".into(),
                },
            );
        }
        ret.send_command(CommandBody::Capability).await?;
        ret.read_response(&mut res).await?;

        fn parse_capabilities(bytes: &[u8], hostname: &str) -> Result<IndexSet<Box<[u8]>>> {
            protocol_parser::capabilities(bytes)
                .map(|(_, v)| {
                    v.into_iter()
                        .map(|v| v.to_vec().into_boxed_slice())
                        .collect()
                })
                .map_err(|err| {
                    Error::new(format!(
                        "Could not connect to {}: could not parse CAPABILITY response: `{}`",
                        hostname,
                        String::from_utf8_lossy(bytes).as_ref().trim_at_boundary(40)
                    ))
                    .set_source(Some(Box::new(Error::from(err))))
                    .set_kind(ErrorKind::ProtocolError)
                })
        }

        let capabilities: IndexSet<Box<[u8]>> = {
            let capabilities = res
                .split_rn()
                .find(|l| l.starts_with(b"* CAPABILITY"))
                .ok_or_else(|| {
                    Error::new(format!(
                        "Could not connect to {hostname}: could not parse CAPABILITY response: \
                         `{}`",
                        String::from_utf8_lossy(&res).as_ref().trim_at_boundary(40)
                    ))
                    .set_details("Response does not start with `* CAPABILITY`.")
                    .set_kind(ErrorKind::ProtocolError)
                })
                .and_then(|res| parse_capabilities(res, &hostname));

            match capabilities {
                Err(err) => {
                    log::debug!("{}: {}", uid_store.account_name, err);
                    return Err(err);
                }
                Ok(v) => v,
            }
        };
        if let Some(preauth_msg) = res
            .split_rn()
            .into_iter()
            .find_map(|l| l.strip_prefix(b"* PREAUTH"))
        {
            ret.preauthed = true;
            if send_state_changes {
                let preauth_msg = String::from_utf8_lossy(preauth_msg);
                let preauth_msg = preauth_msg.trim();
                (uid_store.event_consumer)(
                    uid_store.account_hash,
                    BackendEvent::AccountStateChange {
                        message: if preauth_msg.is_empty() {
                            "Connection was automatically authenticated by server".into()
                        } else {
                            format!(
                                "Connection was automatically authenticated by server: \
                                 {preauth_msg}"
                            )
                            .into()
                        },
                    },
                );
            }
        }

        if !capabilities
            .iter()
            .any(|cap| cap.eq_ignore_ascii_case(b"IMAP4rev1"))
        {
            return Err(Error::new(format!(
                "Could not connect to {hostname}: server is not IMAP4rev1 compliant",
            ))
            .set_kind(ErrorKind::ProtocolNotSupported));
        }

        Ok((capabilities, ret))
    }

    pub async fn read_response(&mut self, ret: &mut Vec<u8>) -> Result<()> {
        let id = match self.protocol {
            ImapProtocol::IMAP { .. } => format!("M{} ", self.cmd_id.0 - 1).into_bytes(),
            ImapProtocol::ManageSieve => Vec::new(),
        };
        self.read_lines(ret, Some(&id), true).await?;
        Ok(())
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
                            return Err(Error::new("Disconnected"));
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
        //imap_log!(trace, self, "returning IMAP response:\n{:?}", &ret);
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
                    _ = write!(&mut self.last_cmd, "M{} {:?}", self.cmd_id, command.body);
                    if matches!(command.body, CommandBody::Login { .. }) {
                        imap_log!(trace, self, "sent: M{} LOGIN ..", self.cmd_id);
                    } else {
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
                    if !command.starts_with(b"LOGIN") {
                        let command = String::from_utf8_lossy(command);
                        imap_log!(trace, self, "sent: M{} {}", self.cmd_id, command);
                        _ = write!(&mut self.last_cmd, "M{} {command}", self.cmd_id);
                    } else {
                        imap_log!(trace, self, "sent: M{} LOGIN ..", self.cmd_id);
                        _ = write!(&mut self.last_cmd, "M{} LOGIN ..", self.cmd_id);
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

    pub async fn send_literal(&mut self, data: &[u8]) -> Result<()> {
        self.inner.write_all(data).await?;
        self.inner.write_all(b"\r\n").await?;
        self.inner.flush().await?;
        Ok(())
    }

    pub async fn send_raw(&mut self, raw: &[u8]) -> Result<()> {
        self.inner.write_all(raw).await?;
        self.inner.write_all(b"\r\n").await?;
        self.inner.flush().await?;
        Ok(())
    }
}

#[derive(Debug)]
pub struct ImapConnectionState {
    pub server_conf: ImapServerConf,
    pub sync_policy: SyncPolicy,
    pub uid_store: Arc<UIDStore>,
    pub msn_index: HashMap<MailboxHash, super::MessageSequenceNumberMap>,
    pub forward_untagged_responses: Option<Vec<BackendEvent>>,
    pub send_state_changes: bool,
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
                sync_policy: if uid_store
                    .keep_offline_cache
                    .load(std::sync::atomic::Ordering::SeqCst)
                {
                    SyncPolicy::Basic
                } else {
                    SyncPolicy::None
                },
                uid_store,
                msn_index: Default::default(),
                send_state_changes,
                forward_untagged_responses: None,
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
                    self.stream = Err(err);
                }
            }
            if self.stream.is_ok() {
                let mut ret = Vec::new();
                if let Err(_err) = async {
                    self.send_command(CommandBody::Noop).await?;
                    self.read_response(&mut ret, RequiredResponses::empty())
                        .await
                }
                .await
                {
                    imap_log!(
                        trace,
                        self,
                        "connect(): connection is probably dead: {:?}",
                        &_err
                    );
                } else {
                    imap_log!(
                        trace,
                        self,
                        "connect(): connection is probably alive, NOOP returned {:?}",
                        &String::from_utf8_lossy(&ret)
                    );
                    return Ok(());
                }
            }
            let new_stream = ImapStream::new(
                &self.state.server_conf,
                self.id.clone(),
                &self.state.uid_store,
                self.state.send_state_changes,
            )
            .await;
            if let Err(err) = new_stream.as_ref() {
                self.state.uid_store.is_online.lock().unwrap().1 = Err(err.clone());
            } else {
                *self.state.uid_store.is_online.lock().unwrap() = (SystemTime::now(), Ok(()));
            }
            let (capabilities, stream) = new_stream?;
            *self.state.uid_store.preauth_capabilities.lock().unwrap() = capabilities.clone();
            *self.state.uid_store.capabilities.lock().unwrap() = capabilities.clone();
            self.stream = Ok(stream);
            self.authenticate().await?;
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
                    if capabilities.contains(&b"CONDSTORE"[..]) && condstore {
                        match self.state.sync_policy {
                            SyncPolicy::None => { /* do nothing, sync is disabled */ }
                            _ => {
                                /* Upgrade to Condstore */
                                let mut ret = Vec::new();
                                if capabilities.contains(&b"ENABLE"[..]) {
                                    self.send_command(CommandBody::Enable {
                                        capabilities: Vec1::from(CapabilityEnable::CondStore),
                                    })
                                    .await?;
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
                                    .await?;
                                }
                                self.read_response(&mut ret, RequiredResponses::empty())
                                    .await?;
                                self.state.sync_policy = SyncPolicy::Condstore;
                            }
                        }
                    }
                    if capabilities.contains(&b"COMPRESS=DEFLATE"[..]) && deflate {
                        let mut ret = Vec::new();
                        self.send_command(CommandBody::compress(CompressionAlgorithm::Deflate))
                            .await?;
                        self.read_response(&mut ret, RequiredResponses::empty())
                            .await?;
                        match ImapResponse::try_from(ret.as_slice())? {
                            ImapResponse::Bye(code) => {
                                log::warn!(
                                    "Could not use COMPRESS=DEFLATE in account `{}`: server \
                                     replied with BYE `{}`. Retrying without deflate compression.",
                                    self.state.uid_store.account_name,
                                    code
                                );
                                self.stream.as_mut()?.protocol.set_deflate(false);
                                return self.connect().await;
                            }
                            ImapResponse::Ok(_) => {
                                let ImapStream {
                                    cmd_id,
                                    last_cmd,
                                    id,
                                    inner,
                                    protocol,
                                    current_mailbox,
                                    timeout,
                                    preauthed,
                                } = std::mem::replace(&mut self.stream, Err(Error::new("")))?;
                                let inner = Async::new(inner.into_inner()?.deflate())?;
                                self.stream = Ok(ImapStream {
                                    cmd_id,
                                    last_cmd,
                                    id,
                                    inner,
                                    protocol,
                                    current_mailbox,
                                    timeout,
                                    preauthed,
                                });
                            }
                            ImapResponse::No(code)
                            | ImapResponse::Bad(code)
                            | ImapResponse::Preauth(code) => {
                                log::warn!(
                                    "Could not use COMPRESS=DEFLATE in account `{}`: server \
                                     replied with {}",
                                    self.state.uid_store.account_name,
                                    code,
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

    pub fn read_response<'a>(
        &'a mut self,
        ret: &'a mut Vec<u8>,
        required_responses: RequiredResponses,
    ) -> Pin<Box<dyn Future<Output = Result<()>> + Send + 'a>> {
        Box::pin(async move {
            let mut response = Vec::new();
            ret.clear();
            self.stream.as_mut()?.read_response(&mut response).await?;
            *self.state.uid_store.is_online.lock().unwrap() = (SystemTime::now(), Ok(()));

            match self.state.server_conf.protocol {
                ImapProtocol::IMAP { .. } if response.trim().is_empty() => {
                    let err: Error = Error::new("Disconnected")
                        .set_kind(ErrorKind::Network(NetworkErrorKind::ConnectionFailed));
                    self.stream = Err(err.clone());
                    Err(err)
                }
                ImapProtocol::IMAP { .. } => {
                    let r: ImapResponse = ImapResponse::try_from(response.as_slice())?;
                    match r {
                        ImapResponse::Bye(ref response_code) => {
                            self.stream = Err(Error::new(format!(
                                "Offline: received BYE: {response_code:?}"
                            )));
                            ret.extend_from_slice(&response);
                            return r.into();
                        }
                        ImapResponse::Bad(ref _response_code)
                        | ImapResponse::No(ref _response_code)
                            if required_responses.intersects(RequiredResponses::NO_OR_BAD) =>
                        {
                            imap_log!(
                                trace,
                                self,
                                "Received expected NO/BAD response: {:?} {:?}",
                                _response_code,
                                String::from_utf8_lossy(&response)
                            );
                        }
                        ImapResponse::Bad(ref response_code)
                        | ImapResponse::No(ref response_code) => {
                            let last_cmd = self
                                .stream
                                .as_ref()
                                .ok()
                                .map(|s| format!("Last sent command was: {}", s.last_cmd));
                            imap_log!(
                                trace,
                                self,
                                "Received BAD/NO response: {:?} {:?}",
                                response_code,
                                String::from_utf8_lossy(&response)
                            );
                            if let Some(ref last_cmd) = last_cmd {
                                imap_log!(trace, self, "{}", last_cmd);
                            }
                            (self.state.uid_store.event_consumer)(
                                self.state.uid_store.account_hash,
                                BackendEvent::Notice {
                                    description: response_code.to_string().into(),
                                    content: last_cmd.map(Into::into),
                                    level: LogLevel::ERROR,
                                },
                            );
                            ret.extend_from_slice(&response);
                            return r.into();
                        }
                        ImapResponse::Ok(_) | ImapResponse::Preauth(_) => {}
                    }
                    for l in response.split_rn() {
                        if required_responses.check(l) {
                            ret.extend_from_slice(l);
                        } else if let Ok(Some(untagged_response)) =
                            super::protocol_parser::untagged_responses(l).map(|(_, v, _)| v)
                        {
                            if let Some(ev) = self.process_untagged(untagged_response).await? {
                                if let Some(forward_untagged_responses) =
                                    &mut self.state.forward_untagged_responses
                                {
                                    forward_untagged_responses.push(ev);
                                } else {
                                    self.add_backend_event(ev);
                                }
                            }
                        } else {
                            ret.extend_from_slice(l);
                        }
                    }
                    if response.is_empty() && ret.is_empty() && !required_responses.is_empty() {
                        let err: Error = Error::new("Disconnected")
                            .set_kind(ErrorKind::Network(NetworkErrorKind::ConnectionFailed));
                        self.stream = Err(err.clone());
                        return Err(err);
                    }
                    Ok(())
                }
                ImapProtocol::ManageSieve => {
                    ret.extend_from_slice(&response);
                    Ok(())
                }
            }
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
                self.stream = Err(err.clone());
                if err.kind.is_network() {
                    self.connect().await?;
                }
                Err(err)
            }
            Ok(cmd_id) => {
                *self.state.uid_store.is_online.lock().unwrap() = (SystemTime::now(), Ok(()));
                Ok(cmd_id)
            }
        }
    }

    pub async fn send_command_raw(&mut self, command: &[u8]) -> Result<usize> {
        match self.stream.as_mut()?.send_command_raw(command).await {
            Err(err) => {
                self.stream = Err(err.clone());
                if err.kind.is_network() {
                    self.connect().await?;
                }
                Err(err)
            }
            Ok(cmd_id) => {
                *self.state.uid_store.is_online.lock().unwrap() = (SystemTime::now(), Ok(()));
                Ok(cmd_id)
            }
        }
    }

    pub async fn send_literal(&mut self, data: &[u8]) -> Result<()> {
        if let Err(err) = self.stream.as_mut()?.send_literal(data).await {
            self.stream = Err(err.clone());
            if err.kind.is_network() {
                self.connect().await?;
            }
            Err(err)
        } else {
            Ok(())
        }
    }

    pub async fn send_raw(&mut self, raw: &[u8]) -> Result<()> {
        if let Err(err) = self.stream.as_mut()?.send_raw(raw).await {
            self.stream = Err(err.clone());
            if err.kind.is_network() {
                self.connect().await?;
            }
            Err(err)
        } else {
            Ok(())
        }
    }

    pub async fn select_mailbox(
        &mut self,
        mailbox_hash: MailboxHash,
        ret: &mut Vec<u8>,
        force: bool,
    ) -> Result<SelectResponse> {
        if let (
            true,
            MailboxSelection::Select {
                mailbox_hash: _,
                latest_response,
            },
        ) = (
            !force,
            self.stream.as_ref()?.current_mailbox.is(&mailbox_hash),
        ) {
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
        self.send_command(CommandBody::select(imap_path.as_str())?)
            .await?;
        self.read_response(ret, RequiredResponses::SELECT).await?;
        imap_log!(
            trace,
            self,
            "{} SELECT response {}",
            imap_path,
            String::from_utf8_lossy(ret)
        );
        let select_response = protocol_parser::select_response(ret).chain_err_summary(|| {
            format!("Could not parse select response for mailbox {imap_path}")
        })?;
        self.state
            .uid_store
            .mailboxes
            .lock()
            .await
            .entry(mailbox_hash)
            .and_modify(|entry| {
                *entry.select.write().unwrap() = Some(select_response.clone());
            });
        {
            let mut permissions = permissions.lock().unwrap();
            permissions.create_messages = !select_response.read_only;
            permissions.remove_messages = !select_response.read_only;
            permissions.set_flags = !select_response.read_only;
            permissions.rename_messages = !select_response.read_only;
            permissions.delete_messages = !select_response.read_only;
        }
        self.stream.as_mut()?.current_mailbox = MailboxSelection::Select {
            mailbox_hash,
            latest_response: select_response.clone(),
        };
        Ok(select_response)
    }

    pub async fn examine_mailbox(
        &mut self,
        mailbox_hash: MailboxHash,
        ret: &mut Vec<u8>,
        force: bool,
    ) -> Result<SelectResponse> {
        if let (
            true,
            MailboxSelection::Examine {
                mailbox_hash: _,
                latest_response,
            }
            | MailboxSelection::Select {
                mailbox_hash: _,
                latest_response,
            },
        ) = (
            !force,
            self.stream.as_ref()?.current_mailbox.is(&mailbox_hash),
        ) {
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
        self.send_command(CommandBody::examine(imap_path.as_str())?)
            .await?;
        self.read_response(ret, RequiredResponses::EXAMINE).await?;

        imap_log!(
            trace,
            self,
            "EXAMINE response {}",
            String::from_utf8_lossy(ret)
        );
        let select_response = protocol_parser::select_response(ret).chain_err_summary(|| {
            format!("Could not parse select response for mailbox {imap_path}")
        })?;
        self.stream.as_mut()?.current_mailbox = MailboxSelection::Examine {
            mailbox_hash,
            latest_response: select_response.clone(),
        };
        Ok(select_response)
    }

    pub async fn unselect(&mut self) -> Result<()> {
        match self.stream.as_mut()?.current_mailbox.take() {
            MailboxSelection::Examine { .. } | MailboxSelection::Select { .. } => {
                let mut response = Vec::with_capacity(8 * 1024);
                if self
                    .state
                    .uid_store
                    .capabilities
                    .lock()
                    .unwrap()
                    .iter()
                    .any(|cap| cap.eq_ignore_ascii_case(b"UNSELECT"))
                {
                    self.send_command(CommandBody::Unselect).await?;
                    self.read_response(&mut response, RequiredResponses::empty())
                        .await?;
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
                    self.send_command(CommandBody::select(nonexistent)?).await?;
                    self.read_response(&mut response, RequiredResponses::NO_OR_BAD)
                        .await?;
                }
            }
            MailboxSelection::None => {}
        }
        Ok(())
    }

    #[inline]
    pub fn add_refresh_event(&self, ev: RefreshEvent) {
        self.add_backend_event(BackendEvent::Refresh(ev));
    }

    pub fn add_backend_event(&self, ev: BackendEvent) {
        (self.state.uid_store.event_consumer)(self.state.uid_store.account_hash, ev);
    }

    pub async fn create_uid_msn_cache(
        &mut self,
        mailbox_hash: MailboxHash,
    ) -> Result<std::collections::BTreeSet<UID>> {
        let mut response = Vec::new();
        self.examine_mailbox(mailbox_hash, &mut response, false)
            .await?;
        self.send_command(CommandBody::search(
            None,
            SearchKey::SequenceSet(SequenceSet::from(..)).into(),
            true,
        ))
        .await?;
        self.read_response(&mut response, RequiredResponses::SEARCH)
            .await?;
        let msn_index = self.state.msn_index.entry(mailbox_hash).or_default();
        msn_index.recreate_from_search_results(&response)
    }

    pub async fn authenticate(&mut self) -> Result<()> {
        if self.stream.as_ref()?.preauthed {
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
                let required_auth_responses =
                    RequiredResponses::CAPABILITY | RequiredResponses::NO_OR_BAD;
                let mut response = Vec::new();
                let mut capabilities = self.state.uid_store.capabilities.lock().unwrap().clone();
                let has_sasl_ir: bool = capabilities
                    .iter()
                    .any(|cap| cap.eq_ignore_ascii_case(b"SASL-IR"));
                if self.state.send_state_changes {
                    (self.state.uid_store.event_consumer)(
                        self.state.uid_store.account_hash,
                        BackendEvent::AccountStateChange {
                            message: "Attempting authentication.".into(),
                        },
                    );
                }

                if oauth2 {
                    let is_xoauth2 = if capabilities
                        .iter()
                        .any(|cap| cap.eq_ignore_ascii_case(b"AUTH=OAUTHBEARER"))
                    {
                        false
                    } else if capabilities
                        .iter()
                        .any(|cap| cap.eq_ignore_ascii_case(b"AUTH=XOAUTH2"))
                    {
                        true
                    } else {
                        return Err(Error::new(format!(
                            "Could not connect to {hostname}: OAUTH2 is enabled but server did \
                             not return AUTH=OAUTHBEARER or AUTH=XOAUTH2 capability. Returned \
                             capabilities were: {}",
                            capabilities
                                .iter()
                                .map(|capability| String::from_utf8_lossy(capability).to_string())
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
                        self.send_literal(base64.encode(&secret).as_bytes()).await?;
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
                            self.send_literal(b"\r\n").await?;
                        } else {
                            self.send_literal(b"*\r\n").await?;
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
                    if !capabilities
                        .iter()
                        .any(|cap| cap.eq_ignore_ascii_case(b"AUTH=ANONYMOUS"))
                    {
                        return Err(Error::new(format!(
                            "Could not connect to {hostname}: AUTH=ANONYMOUS is enabled but \
                             server did not return AUTH=ANONYMOUS capability. Returned \
                             capabilities were: {}",
                            capabilities
                                .iter()
                                .map(|capability| String::from_utf8_lossy(capability).to_string())
                                .collect::<Vec<String>>()
                                .join(" ")
                        ))
                        .set_kind(ErrorKind::Authentication));
                    }
                    self.send_command(CommandBody::authenticate(AuthMechanism::from(
                        Atom::try_from("ANONYMOUS").expect("atom"),
                    )))
                    .await?;
                    self.read_response(&mut response, required_auth_responses)
                        .await?;
                    if let Ok(imap_response) = ImapResponse::try_from(response.as_slice()) {
                        if let Err(err) = imap_response.into() {
                            return Err(Error::new(format!(
                                "Cannot authenticate to {hostname} with AUTH=ANONYMOUS",
                            ))
                            .set_details(format!("Server replied with {err}"))
                            .set_kind(ErrorKind::Authentication));
                        }
                    }
                } else if capabilities
                    .iter()
                    .any(|cap| cap.eq_ignore_ascii_case(b"AUTH=PLAIN"))
                {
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
                    if has_sasl_ir {
                        self.send_command(CommandBody::authenticate_with_ir(
                            AuthMechanism::Plain,
                            credentials.as_bytes(),
                        ))
                        .await?;
                    } else {
                        self.send_command(CommandBody::authenticate(AuthMechanism::Plain))
                            .await?;
                        self.wait_for_continuation_request().await?;
                        self.send_literal(base64.encode(credentials).as_bytes())
                            .await?;
                    }
                    self.read_response(&mut response, required_auth_responses)
                        .await?;
                    if let Ok(imap_response) = ImapResponse::try_from(response.as_slice()) {
                        if let Err(err) = imap_response.into() {
                            return Err(Error::new(format!(
                                "Cannot authenticate to {hostname} with AUTH=PLAIN",
                            ))
                            .set_details(format!("Server replied with {err}"))
                            .set_kind(ErrorKind::Authentication));
                        }
                    }
                } else {
                    // Fallback to LOGIN
                    if capabilities
                        .iter()
                        .any(|cap| cap.eq_ignore_ascii_case(b"LOGINDISABLED"))
                    {
                        return Err(Error::new(format!(
                            "Could not connect to {hostname}: server does not accept the LOGIN \
                             command",
                        ))
                        .set_details(format!(
                            "Server has the capability LOGINDISABLED set. Returned capabilities \
                             were: {}",
                            capabilities
                                .iter()
                                .map(|capability| String::from_utf8_lossy(capability).to_string())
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

                    self.send_command(CommandBody::Login {
                        username,
                        password: Secret::new(password),
                    })
                    .await?;
                    self.read_response(&mut response, required_auth_responses)
                        .await?;
                    if let Ok(imap_response) = ImapResponse::try_from(response.as_slice()) {
                        if let Err(err) = imap_response.into() {
                            return Err(Error::new(format!(
                                "Cannot authenticate to {hostname} with LOGIN",
                            ))
                            .set_details(format!("Server replied with {err}"))
                            .set_kind(ErrorKind::Authentication));
                        }
                    }
                }
                let mut new_capabilities = IndexSet::new();
                for l in response
                    .split_rn()
                    .filter(|l| l.starts_with(b"* CAPABILITY"))
                {
                    new_capabilities.extend(
                        protocol_parser::capabilities(l)
                            .map(|(_, v)| v.into_iter().map(|v| v.to_vec().into_boxed_slice()))
                            .map_err(|err| {
                                Error::new(format!(
                                    "Could not connect to {hostname}: could not parse CAPABILITY \
                                     response: `{}`",
                                    String::from_utf8_lossy(l).as_ref().trim_at_boundary(40)
                                ))
                                .set_source(Some(Box::new(Error::from(err))))
                                .set_kind(ErrorKind::ProtocolError)
                            })?,
                    );
                }
                if new_capabilities.is_empty() {
                    self.send_command(CommandBody::Capability).await?;
                    self.read_response(&mut response, RequiredResponses::CAPABILITY)
                        .await?;
                    for l in response
                        .split_rn()
                        .filter(|l| l.starts_with(b"* CAPABILITY"))
                    {
                        new_capabilities.extend(
                            protocol_parser::capabilities(l)
                                .map(|(_, v)| v.into_iter().map(|v| v.to_vec().into_boxed_slice()))
                                .map_err(|err| {
                                    Error::new(format!(
                                        "Could not connect to {hostname}: could not parse \
                                         CAPABILITY response: `{}`",
                                        String::from_utf8_lossy(l).as_ref().trim_at_boundary(40)
                                    ))
                                    .set_source(Some(Box::new(Error::from(err))))
                                    .set_kind(ErrorKind::ProtocolError)
                                })?,
                        );
                    }
                }
                capabilities = new_capabilities.clone();
                *self.state.uid_store.capabilities.lock().unwrap() = new_capabilities;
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
                ) && capabilities.contains(b"ID".as_slice())
                {
                    self.send_command(CommandBody::Id { parameters: None })
                        .await?;
                    match self
                        .stream
                        .as_mut()?
                        .read_response(&mut response)
                        .await
                        .and_then(|()| Ok(id_ext_response(&response)?))
                    {
                        Ok((_, res @ Some(_))) => {
                            *self.state.uid_store.server_id.lock().unwrap() = res;
                        }
                        Ok((_, None)) => {}
                        Err(err) => {
                            log::warn!(
                                "Could not parse ID command response from {hostname} server. \
                                 Consider turning ID use off. Error was: {err}"
                            );
                        }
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
            self.add_backend_event(ev);
        }
        Ok(())
    }

    pub async fn is_online(&mut self) -> Result<()> {
        imap_log!(trace, self, "is_online");
        match timeout_fn(self.state.uid_store.timeout, self.connect()).await {
            Ok(Ok(())) => Ok(()),
            Err(err) | Ok(Err(err)) => {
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
        let mut response = Vec::with_capacity(8 * 1024);
        self.select_mailbox(mailbox_hash, &mut response, true)
            .await?;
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
            let has_literal_plus: bool = capabilities
                .iter()
                .any(|cap| cap.eq_ignore_ascii_case(b"LITERAL+"));
            let has_literal_minus: bool = capabilities
                .iter()
                .any(|cap| cap.eq_ignore_ascii_case(b"LITERAL-"));
            drop(capabilities);
            if has_literal_plus || (has_literal_minus && bytes.len() <= 4096) {
                Literal::try_from(bytes)?.into_non_sync()
            } else {
                Literal::try_from(bytes)?
            }
        };
        self.send_command(CommandBody::append(path, flags, None, data)?)
            .await?;
        // [ref:TODO]: check for APPENDUID [RFC4315 - UIDPLUS]
        self.read_response(&mut response, RequiredResponses::empty())
            .await?;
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

        let mut response = Vec::with_capacity(8 * 1024);
        self.examine_mailbox(mailbox_hash, &mut response, false)
            .await?;
        self.send_command_raw(format!("UID SEARCH CHARSET UTF-8 {}", query_str.trim()).as_bytes())
            .await?;
        self.read_response(&mut response, RequiredResponses::SEARCH)
            .await?;
        imap_log!(
            trace,
            self,
            "searching for {} returned: {}",
            query_str,
            String::from_utf8_lossy(&response)
        );

        for l in response.split_rn() {
            if l.starts_with(b"* SEARCH") {
                let uid_index = self.state.uid_store.uid_index.lock()?;
                return Ok(Vec::from_iter(
                    String::from_utf8_lossy(l[b"* SEARCH".len()..].trim())
                        .split_whitespace()
                        .map(UID::from_str)
                        .filter_map(std::result::Result::ok)
                        .filter_map(|uid| uid_index.get(&(mailbox_hash, uid)))
                        .copied(),
                ));
            }
        }
        Err(Error::new(String::from_utf8_lossy(&response).to_string()))
    }
}
