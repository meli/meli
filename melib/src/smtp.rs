/*
 * meli - smtp
 *
 * Copyright 2020 Manos Pitsidianakis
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
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with meli. If not, see <http://www.gnu.org/licenses/>.
 */

#![allow(clippy::just_underscores_and_digits)]
#![allow(clippy::needless_lifetimes)]

//! SMTP client support
//!
//! This module implements a client for the SMTP protocol as specified by [RFC
//! 5321 Simple Mail Transfer Protocol](https://www.rfc-editor.org/rfc/rfc5321).
//!
//! The connection and methods are `async` and uses the `smol` runtime.
//!# Example
//!
//! ```no_run
//! use melib::{conf::Secret, email::address::Address, error::Result, smtp::*};
//!
//! let conf = SmtpServerConf {
//!     hostname: Secret::Value("smtp.example.com".into()),
//!     port: 587,
//!     security: SmtpSecurity::StartTLS {
//!         danger_accept_invalid_certs: false,
//!     },
//!     envelope_from: String::new(),
//!     extensions: SmtpExtensionSupport::default(),
//!     trace: true,
//!     auth: SmtpAuth::Auto {
//!         username: Secret::Value("l15".into()),
//!         password: Secret::Evaluate {
//!             command: "gpg2 --no-tty -q -d ~/.passwords/mail.gpg".into(),
//!             store_in_memory: false,
//!         },
//!         require_auth: true,
//!         auth_type: SmtpAuthType::default(),
//!     },
//! };
//!
//! std::thread::Builder::new()
//!     .spawn(move || {
//!         let ex = smol::Executor::new();
//!         futures::executor::block_on(ex.run(futures::future::pending::<()>()));
//!     })
//!     .unwrap();
//!
//! let mut conn = futures::executor::block_on(SmtpConnection::new_connection(conf)).unwrap();
//! futures::executor::block_on(conn.mail_transaction(
//!     r#"To: l10@example.com
//! Subject: Fwd: SMTP TEST
//! From: Me <l15@example.com>
//! Message-Id: <E1hSjnr-0003fN-RL@example.com>
//! Date: Mon, 13 Jul 2020 09:02:15 +0300
//!
//! Prescriptions-R-X"#,
//!     Some(&[Address::try_from("foo-chat@example.com").unwrap()]),
//! ))
//! .unwrap();
//! futures::executor::block_on(conn.quit()).unwrap();
//! ```

use std::{borrow::Cow, convert::TryFrom};

use base64::{engine::general_purpose::STANDARD as base64, Engine as _};
use futures::io::{AsyncReadExt as _, AsyncWriteExt as _};
use native_tls::TlsConnector;
use smallvec::SmallVec;
use smol::{unblock, Async as AsyncWrapper};

use crate::{
    conf::Secret,
    email::{address::Address, Envelope},
    error::{Error, ErrorKind, Result, ResultIntoError as _},
    utils::connections::{std_net::connect as tcp_stream_connect, Connection},
};

/// Kind of server security (StartTLS/TLS/None) the client should attempt
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "type")]
pub enum SmtpSecurity {
    #[serde(alias = "starttls", alias = "STARTTLS")]
    StartTLS {
        #[serde(default = "crate::conf::false_val")]
        danger_accept_invalid_certs: bool,
    },
    #[serde(alias = "auto")]
    Auto {
        #[serde(default = "crate::conf::false_val")]
        danger_accept_invalid_certs: bool,
    },
    #[serde(alias = "tls", alias = "TLS")]
    Tls {
        #[serde(default = "crate::conf::false_val")]
        danger_accept_invalid_certs: bool,
    },
    #[serde(alias = "none")]
    None,
}

impl Default for SmtpSecurity {
    fn default() -> Self {
        Self::Auto {
            danger_accept_invalid_certs: false,
        }
    }
}

/// Kind of server authentication the client should attempt
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "type")]
pub enum SmtpAuth {
    #[serde(alias = "none")]
    None,
    #[serde(alias = "auto")]
    Auto {
        username: Secret,
        password: Secret,
        #[serde(default = "crate::conf::true_val")]
        require_auth: bool,
        #[serde(skip_serializing, skip_deserializing, default)]
        auth_type: SmtpAuthType,
    },
    #[serde(alias = "xoauth2")]
    XOAuth2 {
        token: Secret,
        #[serde(default = "crate::conf::true_val")]
        require_auth: bool,
    },
    #[serde(alias = "oauthbearer")]
    OAuthBearer {
        token: Secret,
        #[serde(default = "crate::conf::true_val")]
        require_auth: bool,
    },
    // md5, sasl, etc
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct SmtpAuthType {
    plain: bool,
    login: bool,
}

impl SmtpAuth {
    pub const fn require_auth(&self) -> bool {
        use SmtpAuth::*;
        match self {
            None => false,
            Auto { require_auth, .. }
            | XOAuth2 { require_auth, .. }
            | OAuthBearer { require_auth, .. } => *require_auth,
        }
    }
}

/// Server configuration for connecting the SMTP client
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct SmtpServerConf {
    pub hostname: Secret,
    pub port: u16,
    #[serde(default)]
    pub envelope_from: String,
    pub auth: SmtpAuth,
    #[serde(default)]
    pub security: SmtpSecurity,
    #[serde(default)]
    pub extensions: SmtpExtensionSupport,
    #[serde(default)]
    pub trace: bool,
}

/// Configured SMTP extensions to use
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct SmtpExtensionSupport {
    #[serde(default = "crate::conf::true_val")]
    pub pipelining: bool,
    #[serde(default = "crate::conf::true_val")]
    pub chunking: bool,
    /// [RFC 6152: SMTP Service Extension for 8-bit MIME Transport](https://www.rfc-editor.org/rfc/rfc6152)
    #[serde(alias = "8bitmime", default = "crate::conf::true_val")]
    pub _8bitmime: bool,
    /// Essentially, the PRDR extension to SMTP allows (but does not require) an
    /// SMTP server to issue multiple responses after a message has been
    /// transferred, by mutual consent of the client and server. SMTP
    /// clients that support the PRDR extension then use the expanded
    /// responses as supplemental data to the responses that were received
    /// during the earlier envelope exchange.
    #[serde(default = "crate::conf::true_val")]
    pub prdr: bool,
    #[serde(default = "crate::conf::true_val")]
    pub binarymime: bool,
    /// Resources:
    /// - <http://www.postfix.org/SMTPUTF8_README.html>
    #[serde(default = "crate::conf::true_val")]
    pub smtputf8: bool,
    #[serde(default = "crate::conf::true_val")]
    pub auth: bool,
    #[serde(default = "default_dsn")]
    pub dsn_notify: Option<Cow<'static, str>>,
}

fn default_dsn() -> Option<Cow<'static, str>> {
    Some("FAILURE".into())
}

impl Default for SmtpExtensionSupport {
    fn default() -> Self {
        Self {
            pipelining: true,
            chunking: true,
            prdr: true,
            _8bitmime: true,
            binarymime: true,
            smtputf8: true,
            auth: true,
            dsn_notify: Some("FAILURE".into()),
        }
    }
}

impl SmtpExtensionSupport {
    /// Check that the set extension combinations are valid.
    pub fn validate(&mut self) -> Result<()> {
        if self.binarymime && !self.chunking {
            self.binarymime = false;
            return Err(Error::new(
                "The BINARYMIME service extension can only be used with the \"CHUNKING\" service \
                 extension.",
            ));
        }
        Ok(())
    }
}

/// SMTP client session object.
///
/// See module-wide documentation.
#[derive(Debug)]
pub struct SmtpConnection {
    stream: AsyncWrapper<Connection>,
    read_buffer: String,
    server_conf: SmtpServerConf,
    capabilities: Vec<String>,
}

impl SmtpConnection {
    /// Performs connection and if configured: TLS negotiation and SMTP AUTH
    pub async fn new_connection(mut server_conf: SmtpServerConf) -> Result<Self> {
        let hostname = server_conf
            .hostname
            .value_with_timeout(std::time::Duration::new(4, 0))
            .await
            .chain_err_summary(|| "hostname")?;
        let mut res = String::with_capacity(8 * 1024);
        let stream = match server_conf.security {
            SmtpSecurity::Auto {
                danger_accept_invalid_certs,
            }
            | SmtpSecurity::Tls {
                danger_accept_invalid_certs,
            }
            | SmtpSecurity::StartTLS {
                danger_accept_invalid_certs,
            } => {
                let mut connector = TlsConnector::builder();
                if danger_accept_invalid_certs {
                    connector.danger_accept_invalid_certs(true);
                }
                let connector = connector.build()?;

                let addr = (hostname.as_str(), server_conf.port);
                let mut socket = {
                    let conn = Connection::new_tcp(tcp_stream_connect(
                        addr,
                        Some(std::time::Duration::new(4, 0)),
                    )?)
                    .trace(server_conf.trace)
                    .with_id("smtp");

                    AsyncWrapper::new(conn)?
                };
                if matches!(server_conf.security, SmtpSecurity::Auto { .. }) {
                    if server_conf.port == 465 {
                        server_conf.security = SmtpSecurity::Tls {
                            danger_accept_invalid_certs,
                        };
                    } else if server_conf.port == 587 {
                        server_conf.security = SmtpSecurity::StartTLS {
                            danger_accept_invalid_certs,
                        };
                    } else {
                        return Err(Error::new(
                            "Please specify what SMTP security transport to use explicitly \
                             instead of `auto`.",
                        ));
                    }
                }

                if !matches!(server_conf.security, SmtpSecurity::Tls { .. }) {
                    read_lines(&mut socket, &mut res, &mut String::new())
                        .await
                        .and_then(|reply| {
                            check_expected_reply_code(reply, Some((ReplyCode::_220, &[])))
                        })?;
                }
                if !matches!(server_conf.security, SmtpSecurity::Tls { .. }) {
                    socket.write_all(b"EHLO meli-email.org\r\n").await?;
                }
                if matches!(server_conf.security, SmtpSecurity::StartTLS { .. }) {
                    read_lines(&mut socket, &mut res, &mut String::new())
                        .await
                        .and_then(|reply| {
                            check_expected_reply_code(reply, Some((ReplyCode::_250, &[])))
                        })?;
                    socket.write_all(b"STARTTLS\r\n").await?;
                    read_lines(&mut socket, &mut res, &mut String::new())
                        .await
                        .and_then(|reply| {
                            check_expected_reply_code(reply, Some((ReplyCode::_220, &[])))
                        })?;
                }

                let mut ret = {
                    let socket = socket.into_inner()?.trace(false);
                    let path = hostname.clone();

                    socket.set_nonblocking(false)?;
                    let conn = unblock(move || connector.connect(&path, socket)).await?;
                    AsyncWrapper::new({
                        Connection::new_tls(conn)
                            .trace(server_conf.trace)
                            .with_id("smtp")
                    })?
                };
                if matches!(server_conf.security, SmtpSecurity::Tls { .. }) {
                    read_lines(&mut ret, &mut res, &mut String::new())
                        .await
                        .and_then(|reply| {
                            check_expected_reply_code(reply, Some((ReplyCode::_220, &[])))
                        })?;
                }
                ret.write_all(b"EHLO meli-email.org\r\n").await?;
                ret
            }
            SmtpSecurity::None => {
                let addr = (hostname.as_str(), server_conf.port);
                let mut ret = AsyncWrapper::new({
                    Connection::new_tcp(tcp_stream_connect(
                        addr,
                        Some(std::time::Duration::new(4, 0)),
                    )?)
                    .trace(server_conf.trace)
                    .with_id("smtp")
                })?;
                res.clear();
                let reply = read_lines(&mut ret, &mut res, &mut String::new())
                    .await
                    .and_then(|reply| {
                        check_expected_reply_code(reply, Some((ReplyCode::_220, &[])))
                    })?;
                let code = reply.code;
                let result: Result<ReplyCode> = reply.into();
                result?;
                if code != ReplyCode::_220 {
                    return Err(Error::new(format!(
                        "SMTP Server didn't reply with a 220 greeting: {:?}",
                        Reply::new(&res, code)
                    )));
                }
                ret.write_all(b"EHLO meli-email.org\r\n").await?;
                ret
            }
        };
        let mut ret = Self {
            stream,
            read_buffer: String::new(),
            server_conf: server_conf.clone(),
            capabilities: Vec::new(),
        };
        let no_auth_needed: bool =
            ret.server_conf.auth == SmtpAuth::None || !ret.server_conf.auth.require_auth();
        let mut auth_plain_support = false;
        let mut auth_login_support = false;
        let mut auth_xoauth2_support = false;
        let mut auth_oauthbearer_support = false;
        {
            let pre_auth_extensions_reply = ret
                .read_lines(&mut res)
                .await
                .and_then(|reply| check_expected_reply_code(reply, Some((ReplyCode::_250, &[]))))?;
            for l in pre_auth_extensions_reply
                .lines
                .iter()
                .filter(|l| l.starts_with("AUTH"))
            {
                let l = l["AUTH ".len()..].trim();
                for _type in l.split_whitespace() {
                    if _type == "PLAIN" {
                        auth_plain_support = true;
                    } else if _type == "LOGIN" {
                        auth_login_support = true;
                    } else if _type == "XOAUTH2" {
                        auth_xoauth2_support = true;
                    } else if _type == "OAUTHBEARER" {
                        auth_oauthbearer_support = true;
                    }
                }
            }
            ret.set_extension_support(pre_auth_extensions_reply);
        }
        if let SmtpAuth::Auto {
            ref mut auth_type, ..
        } = ret.server_conf.auth
        {
            auth_type.plain = auth_plain_support;
            auth_type.login = auth_login_support;
        }
        if !no_auth_needed {
            match &ret.server_conf.auth {
                SmtpAuth::None => {}
                SmtpAuth::Auto {
                    username,
                    password,
                    auth_type,
                    ..
                } => {
                    let username = username
                        .value_with_timeout(std::time::Duration::new(4, 0))
                        .await
                        .chain_err_summary(|| "username")?;
                    let password = password
                        .value_with_timeout(std::time::Duration::new(4, 0))
                        .await
                        .chain_err_summary(|| "password")?;
                    if auth_type.login {
                        ret.send_command(&[b"AUTH LOGIN"]).await?;
                        ret.read_lines(&mut res)
                            .await
                            .and_then(|reply| {
                                check_expected_reply_code(reply, Some((ReplyCode::_334, &[])))
                            })
                            .chain_err_kind(ErrorKind::Authentication)?;
                        let buf = base64.encode(&username);
                        ret.stream.write_all(buf.as_bytes()).await?;
                        ret.stream.write_all(b"\r\n").await?;
                        ret.stream.flush().await?;
                        ret.read_lines(&mut res)
                            .await
                            .and_then(|reply| {
                                check_expected_reply_code(reply, Some((ReplyCode::_334, &[])))
                            })
                            .chain_err_kind(ErrorKind::Authentication)?;
                        let buf = base64.encode(&password);
                        ret.stream.write_all(buf.as_bytes()).await?;
                        ret.stream.write_all(b"\r\n").await?;
                        ret.stream.flush().await?;
                    } else if auth_type.plain {
                        // # RFC 4616 The PLAIN SASL Mechanism
                        // # https://www.ietf.org/rfc/rfc4616.txt
                        // message   = [authzid] UTF8NUL authcid UTF8NUL passwd
                        // authcid   = 1*SAFE ; MUST accept up to 255 octets
                        // authzid   = 1*SAFE ; MUST accept up to 255 octets
                        // passwd    = 1*SAFE ; MUST accept up to 255 octets
                        // UTF8NUL   = %x00 ; UTF-8 encoded NUL character
                        let username_password = {
                            let mut buf = Vec::with_capacity(2 + username.len() + password.len());
                            buf.push(b'\0');
                            buf.extend(username.as_bytes().to_vec());
                            buf.push(b'\0');
                            buf.extend(password.as_bytes());
                            base64.encode(buf)
                        };
                        ret.send_command(&[b"AUTH PLAIN ", username_password.as_bytes()])
                            .await?;
                    } else {
                        return Err(Error::new(format!(
                            "SMTP Server {hostname} doesn't advertise PLAIN/LOGIN Authentication \
                             support"
                        ))
                        .set_details(format!(
                            "Server reported these capabilities: {capabilities:?}",
                            capabilities = ret.capabilities
                        ))
                        .set_kind(ErrorKind::Authentication));
                    }
                    ret.read_lines(&mut res)
                        .await
                        .and_then(|reply| {
                            check_expected_reply_code(reply, Some((ReplyCode::_235, &[])))
                        })
                        .chain_err_kind(ErrorKind::Authentication)?;
                    ret.send_command(&[b"EHLO meli-email.org"]).await?;
                }
                SmtpAuth::XOAuth2 { token, .. } => {
                    if !auth_xoauth2_support {
                        return Err(Error::new(format!(
                            "SMTP Server {hostname} doesn't advertise XOAUTH2 Authentication \
                             support"
                        ))
                        .set_details(format!(
                            "Server reported these capabilities: {capabilities:?}",
                            capabilities = ret.capabilities
                        ))
                        .set_kind(ErrorKind::Authentication));
                    }
                    let password_token = token
                        .value_with_timeout(std::time::Duration::new(4, 0))
                        .await
                        .chain_err_summary(|| "SMTP XOAUTH2 token")?;
                    // https://developers.google.com/gmail/imap/xoauth2-protocol#smtp_protocol_exchange
                    ret.send_command(&[b"AUTH XOAUTH2 ", password_token.as_bytes()])
                        .await?;
                    ret.read_lines(&mut res)
                        .await
                        .and_then(|reply| {
                            check_expected_reply_code(reply, Some((ReplyCode::_235, &[])))
                        })
                        .chain_err_kind(ErrorKind::Authentication)?;
                    ret.send_command(&[b"EHLO meli-email.org"]).await?;
                }
                SmtpAuth::OAuthBearer { token, .. } => {
                    if !auth_oauthbearer_support {
                        return Err(Error::new(format!(
                            "SMTP Server {hostname} doesn't advertise OAUTHBEARER Authentication \
                             support"
                        ))
                        .set_details(format!(
                            "Server reported these capabilities: {capabilities:?}",
                            capabilities = ret.capabilities
                        ))
                        .set_kind(ErrorKind::Authentication));
                    }
                    let token = token
                        .value_with_timeout(std::time::Duration::new(4, 0))
                        .await
                        .chain_err_summary(|| "SMTP OAUTHBEARER token")?;
                    let token = base64.encode(token);
                    // https://developers.google.com/gmail/imap/xoauth2-protocol#smtp_protocol_exchange
                    ret.send_command(&[b"AUTH OAUTHBEARER ", token.as_bytes()])
                        .await?;
                    ret.read_lines(&mut res)
                        .await
                        .and_then(|reply| {
                            check_expected_reply_code(reply, Some((ReplyCode::_235, &[])))
                        })
                        .chain_err_kind(ErrorKind::Authentication)?;
                    ret.send_command(&[b"EHLO meli-email.org"]).await?;
                }
            }
            {
                let extensions_reply = ret.read_lines(&mut res).await.and_then(|reply| {
                    check_expected_reply_code(reply, Some((ReplyCode::_250, &[])))
                })?;
                ret.set_extension_support(extensions_reply);
            }
        }
        Ok(ret)
    }

    /// Set a new value for `envelope_from`.
    pub fn set_envelope_from(&mut self, envelope_from: String) {
        self.server_conf.envelope_from = envelope_from;
    }

    fn set_extension_support(&mut self, reply: Reply) {
        debug_assert_eq!(reply.code, ReplyCode::_250);
        let len = reply.lines.len().saturating_sub(1);
        self.capabilities = reply
            .lines
            .iter()
            .take(len)
            .map(|s| s.to_string())
            .collect();
        self.server_conf.extensions.pipelining &= reply.lines.contains(&"PIPELINING");
        self.server_conf.extensions.chunking &= reply.lines.contains(&"CHUNKING");
        self.server_conf.extensions.prdr &= reply.lines.contains(&"PRDR");
        self.server_conf.extensions._8bitmime &= reply.lines.contains(&"8BITMIME");
        // RFC 3030 §3: binarymime can only be active if chunking also is.
        self.server_conf.extensions.binarymime &=
            reply.lines.contains(&"BINARYMIME") && self.server_conf.extensions.chunking;
        self.server_conf.extensions.smtputf8 &= reply.lines.contains(&"SMTPUTF8");
        if !reply.lines.contains(&"DSN") {
            self.server_conf.extensions.dsn_notify = None;
        }
        _ = self.server_conf.extensions.validate();
    }

    pub async fn read_lines<'r>(&mut self, ret: &'r mut String) -> Result<Reply<'r>> {
        read_lines(&mut self.stream, ret, &mut self.read_buffer).await
    }

    pub async fn send_command(&mut self, command: &[&[u8]]) -> Result<()> {
        for c in command {
            self.stream.write_all(c).await?;
        }
        self.stream.write_all(b"\r\n").await?;
        self.stream.flush().await?;
        Ok(())
    }

    /// Sends mail
    pub async fn mail_transaction(&mut self, mail: &str, tos: Option<&[Address]>) -> Result<()> {
        let mut res = String::with_capacity(8 * 1024);
        let mut pipelining_queue: SmallVec<[ExpectedReplyCode; 16]> = SmallVec::new();
        let mut pipelining_results: SmallVec<[Result<ReplyCode>; 16]> = SmallVec::new();
        let mut prdr_results: SmallVec<[Result<ReplyCode>; 16]> = SmallVec::new();
        let dsn_notify = self.server_conf.extensions.dsn_notify.clone();
        let envelope_from = self.server_conf.envelope_from.clone();
        let envelope = Envelope::from_bytes(mail.as_bytes(), None)
            .chain_err_summary(|| "SMTP submission was aborted")?;
        let tos = tos.unwrap_or_else(|| envelope.to());
        if tos.is_empty() && envelope.cc().is_empty() && envelope.bcc().is_empty() {
            return Err(Error::new(
                "SMTP submission was aborted because there was no e-mail address found in the To: \
                 header field. Consider adding recipients.",
            ));
        }
        let mut current_command: SmallVec<[&[u8]; 16]> = SmallVec::new();
        // first step in the procedure is the MAIL command.
        // `MAIL FROM:<reverse-path> [SP <mail-parameters> ] <CRLF>`
        current_command.push(b"MAIL FROM:<");
        if !envelope_from.is_empty() {
            current_command.push(envelope_from.trim().as_bytes());
        } else {
            if envelope.from().is_empty() || envelope.from()[0].get_email().is_empty() {
                return Err(Error::new(
                    "SMTP submission was aborted because there was no e-mail address found in the \
                     From: header field. Consider adding a valid value or setting `envelope_from` \
                     in SMTP client settings",
                ));
            } else if envelope.from().len() != 1 {
                return Err(Error::new(
                    "SMTP submission was aborted because there was more than one e-mail address \
                     found in the From: header field. Consider setting `envelope_from` in SMTP \
                     client settings",
                ));
            }
            current_command.push(envelope.from()[0].get_email().trim().as_bytes());
        }
        current_command.push(b">");
        if self.server_conf.extensions.prdr {
            current_command.push(b" PRDR");
        }
        // binarymime and chunking need to be set together, according to RFC 3030 §3
        if self.server_conf.extensions.binarymime && self.server_conf.extensions.chunking {
            current_command.push(b" BODY=BINARYMIME");
        } else if self.server_conf.extensions._8bitmime {
            current_command.push(b" BODY=8BITMIME");
        }
        self.send_command(&current_command).await?;
        current_command.clear();
        if self.server_conf.extensions.pipelining {
            pipelining_queue.push(Some((ReplyCode::_250, &[])));
        } else {
            let reply = self.read_lines(&mut res).await?;
            if let Err(err) = check_expected_reply_code(reply, Some((ReplyCode::_250, &[]))) {
                _ = self.send_command(&[b"RSET"]).await;
                return Err(err);
            }
        }
        // The second step in the procedure is the RCPT command. This step of the
        // procedure can be repeated any number of times. If accepted, the SMTP
        // server returns a "250 OK" reply. If the mailbox specification is not
        // acceptable for some reason, the server MUST return a reply indicating
        // whether the failure is permanent (i.e., will occur again if
        // the client tries to send the same address again) or temporary (i.e., the
        // address might be accepted if the client tries again later).
        for addr in tos
            .iter()
            .chain(envelope.cc().iter())
            .chain(envelope.bcc().iter())
        {
            macro_rules! send_to_mailbox {
                ($mailbox:expr) => {{
                    if $mailbox.get_email().trim().is_empty() {
                        continue;
                    }
                    current_command.clear();
                    current_command.push(b"RCPT TO:<");
                    current_command.push($mailbox.get_email().trim().as_bytes());
                    if let Some(dsn_notify) = dsn_notify.as_ref() {
                        current_command.push(b"> NOTIFY=");
                        current_command.push(dsn_notify.as_bytes());
                    } else {
                        current_command.push(b">");
                    }
                    self.send_command(&current_command).await?;

                    // <https://www.rfc-editor.org/info/rfc5321/#section-4.3.2>
                    //  S: 250, 251 (but see Section 3.4 for discussion of 251 and 551)
                    // E: 550, 551, 552, 553, 450, 451, 452, 503, 455, 555
                    // `RCPT TO:<forward-path> [ SP <rcpt-parameters> ] <CRLF>`
                    // If accepted, the SMTP server returns a "250 OK" reply and stores the
                    // forward-path.
                    if self.server_conf.extensions.pipelining {
                        pipelining_queue.push(Some((ReplyCode::_250, &[ReplyCode::_251])));
                    } else {
                        let reply = self.read_lines(&mut res).await?;
                        if let Err(err) = check_expected_reply_code(
                            reply,
                            Some((ReplyCode::_250, &[ReplyCode::_251])),
                        ) {
                            _ = self.send_command(&[b"RSET"]).await;
                            return Err(err);
                        }
                    }
                }};
            }

            match addr {
                Address::Mailbox(_) => send_to_mailbox!(addr),
                Address::Group(g) => {
                    for m in &g.mailbox_list {
                        send_to_mailbox!(m);
                    }
                }
            }
        }

        // Client SMTP implementations that employ pipelining MUST check ALL statuses
        // associated with each command in a group. For example, if none of
        for expected_reply_code in pipelining_queue {
            let reply = self.read_lines(&mut res).await?;
            let reply = match check_expected_reply_code(reply, expected_reply_code) {
                Ok(reply) => reply,
                Err(err) => {
                    _ = self.send_command(&[b"RSET"]).await;
                    return Err(err);
                }
            };
            pipelining_results.push(reply.into());
        }

        // Since it has been a common source of errors, it is worth noting that spaces
        // are not permitted on either side of the colon following FROM in the
        // MAIL command or TO in the RCPT command. The syntax is exactly as
        // given above.

        if self.server_conf.extensions.binarymime {
            let mail_length = format!("{}", mail.len());
            self.send_command(&[b"BDAT ", mail_length.as_bytes(), b" LAST"])
                .await?;
            self.stream.write_all(mail.as_bytes()).await?;
        } else {
            // The third step in the procedure is the DATA command
            // (or some alternative specified in a service extension).
            // DATA `<CRLF>`
            self.send_command(&[b"DATA"]).await?;

            // If accepted, the SMTP server returns a 354 Intermediate reply and considers
            // all succeeding lines up to but not including the end of mail data
            // indicator to be the message text. When the end of text is
            // successfully received and stored, the SMTP-receiver sends a "250
            // OK" reply.
            {
                let reply = self.read_lines(&mut res).await?;
                if let Err(err) = check_expected_reply_code(reply, Some((ReplyCode::_354, &[]))) {
                    _ = self.send_command(&[b"RSET"]).await;
                    return Err(err);
                }
            }

            // Before sending a line of mail text, the SMTP client checks the first
            // character of the line.If it is a period, one additional period is
            // inserted at the beginning of the line.
            for line in mail.lines() {
                if line.starts_with('.') {
                    self.stream.write_all(b".").await?;
                }
                self.stream.write_all(line.as_bytes()).await?;
                self.stream.write_all(b"\r\n").await?;
            }

            // The mail data are terminated by a line containing only a period, that is, the
            // character sequence "`<CRLF>`.`<CRLF>`", where the first `<CRLF>` is
            // actually the terminator of the previous line (see Section 4.5.2).
            // This is the end of mail data indication.
            self.stream.write_all(b".\r\n").await?;
        }
        self.stream.flush().await?;

        // The end of mail data indicator also confirms the mail transaction and tells
        // the SMTP server to now process the stored recipients and mail data.
        // If accepted, the SMTP server returns a "250 OK" reply.
        let reply_code = {
            let reply = self.read_lines(&mut res).await?;
            let reply = match check_expected_reply_code(
                reply,
                Some((
                    ReplyCode::_250,
                    if self.server_conf.extensions.prdr {
                        &[ReplyCode::_353]
                    } else {
                        &[]
                    },
                )),
            ) {
                Ok(reply) => reply,
                Err(err) => {
                    _ = self.send_command(&[b"RSET"]).await;
                    return Err(err);
                }
            };
            reply.code
        };
        // PRDR extension only:
        if reply_code == ReplyCode::_353 {
            // Read one line for each accepted recipient.
            for pipe_result in pipelining_results.iter().skip(1) {
                if pipe_result.is_err() {
                    continue;
                }
                prdr_results.push(self.read_lines(&mut res).await?.into());
            }
        }
        Ok(())
    }

    pub async fn quit(&mut self) -> Result<()> {
        self.send_command(&[b"QUIT"]).await?;

        Ok(())
    }
}

/// Expected reply code in a single or multi-line reply by the server
pub type ExpectedReplyCode = Option<(ReplyCode, &'static [ReplyCode])>;

/// Recognized kinds of SMTP reply codes
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ReplyCode {
    /// System status, or system help reply
    _211,
    /// Help message (Information on how to use the receiver or the meaning of a
    /// particular non-standard command; this reply is useful only to the human
    /// user)
    _214,
    /// `<domain>` Service ready
    _220,
    /// `<domain>` Service closing transmission channel
    _221,
    /// Authentication successful,
    _235,
    /// Requested mail action okay, completed
    _250,
    /// User not local; will forward to `<forward-path>` (See Section 3.4)
    _251,
    /// Cannot VRFY user, but will accept message and attempt delivery (See
    /// Section 3.5.3)
    _252,
    /// rfc4954 AUTH continuation request
    _334,
    /// PRDR specific, eg "content analysis has started|
    _353,
    /// Start mail input; end with `<CRLF>`.`<CRLF>`
    _354,
    /// `<domain>` Service not available, closing transmission channel (This may
    /// be a reply to any command if the service knows it must shut down)
    _421,
    /// Requested mail action not taken: mailbox unavailable (e.g., mailbox busy
    /// or temporarily blocked for policy reasons)
    _450,
    /// Requested action aborted: local error in processing
    _451,
    /// Requested action not taken: insufficient system storage
    _452,
    /// Server unable to accommodate parameters
    _455,
    /// Syntax error, command unrecognized (This may include errors such as
    /// command line too long)
    _500,
    /// Syntax error in parameters or arguments
    _501,
    /// Command not implemented (see Section 4.2.4)
    _502,
    /// Bad sequence of commands
    _503,
    /// Command parameter not implemented
    _504,
    /// Authentication failed
    _535,
    /// Requested action not taken: mailbox unavailable (e.g., mailbox not
    /// found, no access, or command rejected for policy reasons)
    _550,
    /// User not local; please try `<forward-path>` (See Section 3.4)
    _551,
    /// Requested mail action aborted: exceeded storage allocation
    _552,
    /// Requested action not taken: mailbox name not allowed (e.g., mailbox
    /// syntax incorrect)
    _553,
    /// Transaction failed (Or, in the case of a connection-opening response,
    /// "No SMTP service here")
    _554,
    /// MAIL FROM/RCPT TO parameters not recognized or not implemented
    _555,
    /// Authentication required or Must issue a STARTTLS command first
    _530,
}

impl ReplyCode {
    /// Return a description of the reply code in English.
    pub const fn as_str(&self) -> &'static str {
        use ReplyCode::*;
        match self {
            _211 => "System status, or system help reply",
            _214 => "Help message",
            _220 => "Service ready",
            _221 => "Service closing transmission channel",
            _250 => "Requested mail action okay, completed",
            _235 => "Authentication successful",
            _251 => "User not local; will forward",
            _252 => "Cannot VRFY user, but will accept message and attempt delivery",
            _334 => "Intermediate response to the AUTH command",
            _353 => "PRDR specific notice",
            _354 => "Start mail input; end with <CRLF>.<CRLF>",
            _421 => "Service not available, closing transmission channel",
            _450 => "Requested mail action not taken: mailbox unavailable",
            _451 => "Requested action aborted: local error in processing",
            _452 => "Requested action not taken: insufficient system storage",
            _455 => "Server unable to accommodate parameters",
            _500 => "Syntax error, command unrecognized",
            _501 => "Syntax error in parameters or arguments",
            _502 => "Command not implemented",
            _503 => "Bad sequence of commands",
            _504 => "Command parameter not implemented",
            _535 => "Authentication failed",
            _550 => {
                "Requested action not taken: mailbox unavailable (e.g., mailbox not found, no \
                 access, or command rejected for policy reasons)"
            }
            _551 => "User not local",
            _552 => "Requested mail action aborted: exceeded storage allocation",
            _553 => {
                "Requested action not taken: mailbox name not allowed (e.g., mailbox syntax \
                 incorrect)"
            }
            _554 => "Transaction failed",
            _555 => "MAIL FROM/RCPT TO parameters not recognized or not implemented",
            _530 => "Authentication required, or Must issue a STARTTLS command first",
        }
    }

    /// Return the reply code as an integer.
    pub const fn value(&self) -> u16 {
        use ReplyCode::*;
        match self {
            _211 => 211,
            _214 => 214,
            _220 => 220,
            _221 => 221,
            _250 => 250,
            _235 => 235,
            _251 => 251,
            _252 => 252,
            _334 => 334,
            _353 => 353,
            _354 => 354,
            _421 => 421,
            _450 => 450,
            _451 => 451,
            _452 => 452,
            _455 => 455,
            _500 => 500,
            _501 => 501,
            _502 => 502,
            _503 => 503,
            _504 => 504,
            _535 => 535,
            _550 => 550,
            _551 => 551,
            _552 => 552,
            _553 => 553,
            _554 => 554,
            _555 => 555,
            _530 => 530,
        }
    }

    /// Returns `true` if reply code indicates that an error has occurred.
    pub const fn is_err(&self) -> bool {
        use ReplyCode::*;
        matches!(
            self,
            _421 | _450
                | _451
                | _452
                | _455
                | _500
                | _501
                | _502
                | _503
                | _504
                | _535
                | _550
                | _551
                | _552
                | _553
                | _554
                | _555
                | _530
        )
    }
}

/// Parse a [`ReplyCode`] from a string slice of three digits, e.g. `"250"`.
impl TryFrom<&str> for ReplyCode {
    type Error = Error;
    fn try_from(val: &str) -> Result<Self> {
        if val.len() != 3 {
            log::debug!("{}", val);
        }
        debug_assert!(val.len() == 3);
        use ReplyCode::*;
        match val {
            "211" => Ok(_211),
            "214" => Ok(_214),
            "220" => Ok(_220),
            "221" => Ok(_221),
            "235" => Ok(_235),
            "250" => Ok(_250),
            "251" => Ok(_251),
            "252" => Ok(_252),
            "334" => Ok(_334),
            "354" => Ok(_354),
            "421" => Ok(_421),
            "450" => Ok(_450),
            "451" => Ok(_451),
            "452" => Ok(_452),
            "455" => Ok(_455),
            "500" => Ok(_500),
            "501" => Ok(_501),
            "502" => Ok(_502),
            "503" => Ok(_503),
            "504" => Ok(_504),
            "530" => Ok(_530),
            "535" => Ok(_535),
            "550" => Ok(_550),
            "551" => Ok(_551),
            "552" => Ok(_552),
            "553" => Ok(_553),
            "554" => Ok(_554),
            "555" => Ok(_555),
            _ => Err(Error::new(format!("Unknown SMTP reply code: {val}"))),
        }
    }
}

/// Parse a [`ReplyCode`] from a string slice of three digits, e.g. `"250"`.
impl core::str::FromStr for ReplyCode {
    type Err = Error;

    fn from_str(val: &str) -> Result<Self> {
        Self::try_from(val)
    }
}

/// A single line or multi-line server reply, along with its reply code
#[derive(Clone, Debug)]
pub struct Reply<'s> {
    pub code: ReplyCode,
    pub lines: SmallVec<[&'s str; 16]>,
}

impl<'s> From<Reply<'s>> for Result<ReplyCode> {
    fn from(val: Reply<'s>) -> Self {
        if val.code.is_err() {
            let kind = match val.code {
                ReplyCode::_500 => ErrorKind::Bug,
                ReplyCode::_530 | ReplyCode::_535 => ErrorKind::Authentication,
                _ => ErrorKind::None,
            };
            Err(Error::new(val.lines.join("\n"))
                .set_details(format!(
                    "SMTP {code} error: {msg}",
                    code = val.code.value(),
                    msg = val.code.as_str()
                ))
                .set_kind(kind))
        } else {
            Ok(val.code)
        }
    }
}

impl<'s> Reply<'s> {
    /// `s` must be raw SMTP output i.e each line must start with 3 digit reply
    /// code, a space or '-' and end with '\r\n'
    pub fn new(s: &'s str, code: ReplyCode) -> Self {
        let lines: SmallVec<_> = s.lines().map(|l| &l[4..l.len()]).collect();
        Self { lines, code }
    }
}

async fn read_lines<'r>(
    _self: &mut (impl futures::io::AsyncRead + std::marker::Unpin + Send),
    ret: &'r mut String,
    buffer: &mut String,
) -> Result<Reply<'r>> {
    let mut buf: [u8; 1024] = [0; 1024];
    ret.clear();
    ret.extend(buffer.drain(..));
    let mut last_line_idx: usize = 0;
    let mut returned_code: Option<ReplyCode> = None;
    'read_loop: loop {
        while let Some(pos) = ret[last_line_idx..].find("\r\n") {
            // "Formally, a reply is defined to be the sequence: a three-digit code, `<SP>`,
            // one line of text, and `<CRLF>`, or a multiline reply (as defined in the same
            // section)."
            if ret[last_line_idx..].len() < 4
                || !ret[last_line_idx..]
                    .chars()
                    .take(3)
                    .all(|c| c.is_ascii_digit())
            {
                return Err(Error::new(format!("Invalid SMTP reply: {ret}")));
            }
            if let Some(ref returned_code) = returned_code {
                if ReplyCode::try_from(ret[last_line_idx..].get(..3).unwrap())? != *returned_code {
                    buffer.extend(ret.drain(last_line_idx..));
                    if ret.lines().last().unwrap().chars().nth(4).unwrap() != ' ' {
                        return Err(Error::new(format!("Invalid SMTP reply: {ret}")));
                    }
                    break 'read_loop;
                }
                if ret[last_line_idx + 3..].starts_with(' ') {
                    buffer.extend(ret.drain(last_line_idx + pos + "\r\n".len()..));
                    break 'read_loop;
                }
            } else {
                if ret[last_line_idx + 3..].starts_with(' ') {
                    buffer.extend(ret.drain(last_line_idx + pos + "\r\n".len()..));
                    break 'read_loop;
                }
                returned_code = Some(
                    ReplyCode::try_from(&ret[last_line_idx..][..3]).chain_err_summary(|| {
                        format!("Invalid SMTP reply: {:?}", &ret[last_line_idx..][..3])
                    })?,
                );
            }
            last_line_idx += pos + "\r\n".len();
        }
        match _self.read(&mut buf).await {
            Ok(0) => break,
            Ok(b) => {
                ret.push_str(std::str::from_utf8(&buf[0..b]).map_err(|err| {
                    format!(
                        "Invalid SMTP reply {:?}: {err}",
                        String::from_utf8_lossy(&buf[0..b])
                    )
                })?);
            }
            Err(err) => {
                return Err(Error::from(err));
            }
        }
    }
    if ret.len() < 3 {
        return Err(Error::new(format!("Invalid SMTP reply: {ret}")));
    }
    let code = ReplyCode::try_from(&ret[..3])?;
    let reply = Reply::new(ret, code);
    Ok(reply)
}

fn check_expected_reply_code<'r>(
    reply: Reply<'r>,
    expected_reply_code: Option<(ReplyCode, &[ReplyCode])>,
) -> Result<Reply<'r>> {
    if expected_reply_code
        .map(|(exp, exp_list)| exp != reply.code && !exp_list.contains(&reply.code))
        .unwrap_or(false)
    {
        let result: Result<ReplyCode> = reply.clone().into();
        result?;
        return Err(Error::new(format!(
            "SMTP Server didn't reply with expected greeting code {:?}: {:?}",
            expected_reply_code.unwrap(),
            reply
        )));
    }
    Ok(reply)
}
