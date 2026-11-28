/*
 * meli - managesieve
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
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with meli. If not, see <http://www.gnu.org/licenses/>.
 */

use std::{
    sync::{Arc, Mutex},
    time::SystemTime,
};

use crate::{
    backends::prelude::*,
    email::parser::IResult,
    error::{Error, Result},
    get_conf_val,
    imap::{ImapConnection, ImapProtocol, ImapServerConf, UIDStore},
    text::Truncate as _,
};

pub struct ManageSieveConnection {
    pub inner: ImapConnection,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ManageSieveResponse<'a> {
    Ok {
        code: Option<&'a [u8]>,
        message: Option<&'a [u8]>,
    },
    NoBye {
        code: Option<&'a [u8]>,
        message: Option<&'a [u8]>,
    },
}

impl ManageSieveConnection {
    pub fn new(
        account_hash: crate::backends::AccountHash,
        account_name: String,
        s: &AccountSettings,
        event_consumer: crate::backends::BackendEventConsumer,
    ) -> Result<Self> {
        let mut hostname: Secret = get_conf_val!(s["server_hostname"])?;
        let mut username: Secret = get_conf_val!(s["server_username"])?;
        let mut password: Secret = get_conf_val!(s["server_password"])?;
        let port: u16 = get_conf_val!(s["server_port"], 4190)?;
        let danger_accept_invalid_certs: bool =
            get_conf_val!(s["danger_accept_invalid_certs"], false)?;
        let trace: bool = get_conf_val!(s["trace"], false)?;
        let timeout = get_conf_val!(s["timeout"], 16_u64)?;
        let timeout = if timeout == 0 {
            None
        } else {
            Some(std::time::Duration::from_secs(timeout))
        };
        for secret in [&mut hostname, &mut password, &mut username] {
            secret
                .prepopulate(timeout)
                .chain_err_summary(|| {
                    format!(
                        "{}: IMAP ManageSieve backend creation failed",
                        s.name.as_str()
                    )
                })
                .chain_err_kind(ErrorKind::Configuration)?;
        }
        let server_conf = ImapServerConf {
            hostname,
            username,
            password,
            port,
            use_starttls: true,
            use_tls: true,
            trace,
            danger_accept_invalid_certs,
            protocol: ImapProtocol::ManageSieve,
            timeout,
        };
        let uid_store = Arc::new(UIDStore {
            is_online: Arc::new(Mutex::new((
                SystemTime::now(),
                Err(Error::new("Account is uninitialised.")),
            ))),
            ..UIDStore::new(
                Default::default(),
                account_hash,
                account_name.into(),
                event_consumer,
                server_conf.timeout,
                false,
            )
        });
        Ok(Self {
            inner: ImapConnection::new(
                server_conf,
                format!(
                    "{}-ManageSieveConnection",
                    uid_store.account_name.as_ref().trim_at_boundary(25)
                )
                .into(),
                uid_store,
                true,
            ),
        })
    }

    pub async fn connect(&mut self) -> Result<()> {
        self.inner.connect().await
    }

    pub async fn havespace(&self) -> Result<()> {
        Err(Error::new("havespace is not implemented, patches welcome")
            .set_kind(ErrorKind::NotImplemented))
    }

    pub async fn putscript(&mut self, script_name: &[u8], script: &[u8]) -> Result<()> {
        let mut ret = Vec::new();
        self.inner
            .send_raw(format!("Putscript {{{len}+}}", len = script_name.len()).as_bytes())
            .await?;
        self.inner.send_raw(script_name).await?;
        self.inner
            .send_raw(format!(" {{{len}+}}", len = script.len()).as_bytes())
            .await?;
        self.inner.send_raw(script).await?;
        self.inner
            .stream
            .as_mut()?
            .read_lines(&mut ret, Some(b"OK"), false)
            .await?;
        let (_rest, response) = parser::response_oknobye(&ret)?;
        match response {
            ManageSieveResponse::Ok { .. } => Ok(()),
            ManageSieveResponse::NoBye { code, message } => Err(format!(
                "Could not upload script: {} {}",
                code.map(String::from_utf8_lossy).unwrap_or_default(),
                message.map(String::from_utf8_lossy).unwrap_or_default()
            )
            .into()),
        }
    }

    pub async fn listscripts(&mut self) -> Result<Vec<(Vec<u8>, bool)>> {
        let mut ret = Vec::new();
        self.inner.send_command_raw(b"Listscripts").await?;
        self.inner
            .stream
            .as_mut()?
            .read_lines(&mut ret, Some(b"OK"), true)
            .await?;
        let (_rest, scripts) = nom::sequence::terminated(
            parser::listscripts,
            nom::bytes::complete::tag_no_case(b"OK"),
        )(&ret)?;
        Ok(scripts
            .into_iter()
            .map(|(n, a)| (n.to_vec(), a))
            .collect::<Vec<(Vec<u8>, bool)>>())
    }

    pub async fn checkscript(&mut self, script: &[u8]) -> Result<()> {
        let mut ret = Vec::new();
        self.inner
            .send_raw(format!("Checkscript {{{len}+}}", len = script.len()).as_bytes())
            .await?;
        self.inner.send_raw(script).await?;
        self.inner
            .stream
            .as_mut()?
            .read_lines(&mut ret, Some(b"OK"), true)
            .await?;
        let (_rest, response) = parser::response_oknobye(&ret)?;
        match response {
            ManageSieveResponse::Ok { .. } => Ok(()),
            ManageSieveResponse::NoBye { code, message } => Err(format!(
                "Checkscript reply: {} {}",
                code.map(String::from_utf8_lossy).unwrap_or_default(),
                message.map(String::from_utf8_lossy).unwrap_or_default()
            )
            .into()),
        }
    }

    pub async fn setactive(&mut self, script_name: &[u8]) -> Result<()> {
        let mut ret = Vec::new();
        self.inner
            .send_raw(format!("Setactive {{{len}+}}", len = script_name.len()).as_bytes())
            .await?;
        self.inner.send_raw(script_name).await?;
        self.inner
            .stream
            .as_mut()?
            .read_lines(&mut ret, Some(b"OK"), true)
            .await?;
        let (_rest, response) = parser::response_oknobye(&ret)?;
        match response {
            ManageSieveResponse::Ok { .. } => Ok(()),
            ManageSieveResponse::NoBye { code, message } => Err(format!(
                "Could not set active script: {} {}",
                code.map(String::from_utf8_lossy).unwrap_or_default(),
                message.map(String::from_utf8_lossy).unwrap_or_default()
            )
            .into()),
        }
    }

    pub async fn getscript(&mut self, script_name: &[u8]) -> Result<Vec<u8>> {
        let mut ret = Vec::new();
        self.inner
            .send_raw(format!("Getscript {{{len}+}}", len = script_name.len()).as_bytes())
            .await?;
        self.inner.send_raw(script_name).await?;
        self.inner
            .stream
            .as_mut()?
            .read_lines(&mut ret, Some(b"OK"), true)
            .await?;
        let (_rest, response) = parser::getscript(&ret)?;
        match response {
            Ok(script) => Ok(script.to_vec()),
            Err(
                ManageSieveResponse::Ok { code, message }
                | ManageSieveResponse::NoBye { code, message },
            ) => Err(format!(
                "Could not get script: {} {}",
                code.map(String::from_utf8_lossy).unwrap_or_default(),
                message.map(String::from_utf8_lossy).unwrap_or_default()
            )
            .into()),
        }
    }

    pub async fn deletescript(&mut self, script_name: &[u8]) -> Result<()> {
        let mut ret = Vec::new();
        self.inner
            .send_raw(format!("Deletescript {{{len}+}}", len = script_name.len()).as_bytes())
            .await?;
        self.inner.send_raw(script_name).await?;
        self.inner
            .stream
            .as_mut()?
            .read_lines(&mut ret, Some(b"OK"), true)
            .await?;
        let (_rest, response) = parser::response_oknobye(&ret)?;
        match response {
            ManageSieveResponse::Ok { .. } => Ok(()),
            ManageSieveResponse::NoBye { code, message } => Err(format!(
                "Could not delete script: {} {}",
                code.map(String::from_utf8_lossy).unwrap_or_default(),
                message.map(String::from_utf8_lossy).unwrap_or_default()
            )
            .into()),
        }
    }

    pub async fn renamescript(&self) -> Result<()> {
        Err(
            Error::new("renamescript is not implemented, patches welcome")
                .set_kind(ErrorKind::NotImplemented),
        )
    }
}

pub mod parser {
    use std::str::FromStr as _;

    use nom::{
        branch::alt,
        bytes::complete::{is_not, tag, tag_no_case},
        character::complete::{crlf, digit1},
        combinator::{iterator, map, map_res, opt},
        multi::separated_list1,
        sequence::{delimited, pair, preceded, separated_pair, terminated},
    };

    use super::*;

    /// Return a byte sequence surrounded by "s and decoded if necessary
    pub fn quoted_raw(input: &[u8]) -> IResult<&[u8], &[u8]> {
        if input.is_empty() || input[0] != b'"' {
            return Err(nom::Err::Error((input, "empty").into()));
        }

        let mut i = 1;
        while i < input.len() {
            if input[i] == b'\"' && input[i - 1] != b'\\' {
                return Ok((&input[i + 1..], &input[1..i]));
            }
            i += 1;
        }

        Err(nom::Err::Error((input, "no quotes").into()))
    }

    pub fn managesieve_capabilities(input: &[u8]) -> Result<Vec<(&[u8], &[u8])>> {
        let (_, ret) = separated_list1(
            tag(b"\r\n"),
            alt((
                separated_pair(quoted_raw, tag(b" "), quoted_raw),
                map(quoted_raw, |q| (q, &b""[..])),
            )),
        )(input)?;
        Ok(ret)
    }

    pub fn string_token(input: &[u8]) -> IResult<&[u8], &[u8]> {
        // Read a literal ie a byte sequence prefixed with a tag containing its length
        // delimited in {}s
        fn literal(input: &[u8]) -> IResult<&[u8], &[u8]> {
            nom::multi::length_data(delimited(
                tag("{"),
                map_res(digit1, |s| {
                    usize::from_str(unsafe { std::str::from_utf8_unchecked(s) })
                }),
                tag("}\r\n"),
            ))(input)
        }
        if let Ok((r, o)) = literal(input) {
            return Ok((r, o));
        }
        if input.is_empty() || input[0] != b'"' {
            return Err(nom::Err::Error((input, "string_token(): EOF").into()));
        }

        let mut i = 1;
        while i < input.len() {
            if input[i] == b'\"' && input[i - 1] != b'\\' {
                return Ok((&input[i + 1..], &input[1..i]));
            }
            i += 1;
        }

        Err(nom::Err::Error(
            (input, "string_token(): not a quoted phrase").into(),
        ))
    }

    // *(sieve-name [SP "ACTIVE"] CRLF)
    // response-oknobye
    pub fn listscripts(input: &[u8]) -> IResult<&[u8], Vec<(&[u8], bool)>> {
        let mut it = iterator(
            input,
            alt((
                terminated(
                    map(terminated(string_token, tag_no_case(b" ACTIVE")), |r| {
                        (r, true)
                    }),
                    crlf,
                ),
                terminated(map(string_token, |r| (r, false)), crlf),
            )),
        );

        let parsed = (&mut it).collect::<Vec<(&[u8], bool)>>();
        let res: IResult<_, _> = it.finish();
        let (rest, _) = res?;
        Ok((rest, parsed))
    }

    // response-getscript    = (sieve-script CRLF response-ok) /
    //                      response-nobye
    pub fn getscript(
        input: &[u8],
    ) -> IResult<&[u8], std::result::Result<&[u8], ManageSieveResponse<'_>>> {
        if let Ok((rest, resp @ ManageSieveResponse::NoBye { .. })) = response_oknobye(input) {
            return Ok((rest, Err(resp)));
        }
        let (input, sieve_script) = string_token(input)?;
        let (input, _) = crlf(input)?;
        let (input, _) = response_oknobye(input)?;
        Ok((input, Ok(sieve_script)))
    }

    pub fn response_oknobye(input: &[u8]) -> IResult<&[u8], ManageSieveResponse<'_>> {
        alt((
            map(
                terminated(
                    pair(
                        preceded(
                            tag_no_case(b"ok"),
                            opt(preceded(
                                tag(b" "),
                                delimited(tag(b"("), is_not(")"), tag(b")")),
                            )),
                        ),
                        opt(preceded(tag(b" "), string_token)),
                    ),
                    crlf,
                ),
                |(code, message)| ManageSieveResponse::Ok { code, message },
            ),
            map(
                terminated(
                    pair(
                        preceded(
                            alt((tag_no_case(b"no"), tag_no_case(b"bye"))),
                            opt(preceded(
                                tag(b" "),
                                delimited(tag(b"("), is_not(")"), tag(b")")),
                            )),
                        ),
                        opt(preceded(tag(b" "), string_token)),
                    ),
                    crlf,
                ),
                |(code, message)| ManageSieveResponse::NoBye { code, message },
            ),
        ))(input)
    }

    #[cfg(test)]
    mod tests {
        use super::*;

        #[test]
        fn test_managesieve_listscripts() {
            let input_1 = b"\"summer_script\"\r\n\"vacation_script\"\r\n{13}\r\nclever\"script\r\n\"main_script\" ACTIVE\r\nOK";
            assert_eq!(
                terminated(listscripts, tag_no_case(b"OK"))(input_1),
                Ok((
                    &b""[..],
                    vec![
                        (&b"summer_script"[..], false),
                        (&b"vacation_script"[..], false),
                        (&b"clever\"script"[..], false),
                        (&b"main_script"[..], true)
                    ]
                ))
            );

            let input_2 = b"\"summer_script\"\r\n\"main_script\" active\r\nok";
            assert_eq!(
                terminated(listscripts, tag_no_case(b"OK"))(input_2),
                Ok((
                    &b""[..],
                    vec![(&b"summer_script"[..], false), (&b"main_script"[..], true)]
                ))
            );
            let input_3 = b"ok";
            assert_eq!(
                terminated(listscripts, tag_no_case(b"OK"))(input_3),
                Ok((&b""[..], vec![]))
            );
        }

        #[test]
        fn test_managesieve_general() {
            assert_eq!(managesieve_capabilities(b"\"IMPLEMENTATION\" \"Dovecot Pigeonhole\"\r\n\"SIEVE\" \"fileinto reject envelope encoded-character vacation subaddress comparator-i;ascii-numeric relational regex imap4flags copy include variables body enotify environment mailbox date index ihave duplicate mime foreverypart extracttext\"\r\n\"NOTIFY\" \"mailto\"\r\n\"SASL\" \"PLAIN\"\r\n\"STARTTLS\"\r\n\"VERSION\" \"1.0\"\r\n").unwrap(), vec![
            (&b"IMPLEMENTATION"[..],&b"Dovecot Pigeonhole"[..]),
            (&b"SIEVE"[..],&b"fileinto reject envelope encoded-character vacation subaddress comparator-i;ascii-numeric relational regex imap4flags copy include variables body enotify environment mailbox date index ihave duplicate mime foreverypart extracttext"[..]),
            (&b"NOTIFY"[..],&b"mailto"[..]),
            (&b"SASL"[..],&b"PLAIN"[..]),
            (&b"STARTTLS"[..], &b""[..]),
            (&b"VERSION"[..],&b"1.0"[..])]

        );

            let response_ok = b"OK (WARNINGS) \"line 8: server redirect action limit is 2, this redirect might be ignored\"\r\n";
            assert_eq!(
                response_oknobye(response_ok),
                Ok((
                    &b""[..],
                    ManageSieveResponse::Ok {
                        code: Some(&b"WARNINGS"[..]),
                        message: Some(&b"line 8: server redirect action limit is 2, this redirect might be ignored"[..]),
                    }
                ))
            );
            let response_ok = b"OK (WARNINGS)\r\n";
            assert_eq!(
                response_oknobye(response_ok),
                Ok((
                    &b""[..],
                    ManageSieveResponse::Ok {
                        code: Some(&b"WARNINGS"[..]),
                        message: None,
                    }
                ))
            );
            let response_ok =
            b"OK \"line 8: server redirect action limit is 2, this redirect might be ignored\"\r\n";
            assert_eq!(
                response_oknobye(response_ok),
                Ok((
                    &b""[..],
                    ManageSieveResponse::Ok {
                        code: None,
                        message: Some(&b"line 8: server redirect action limit is 2, this redirect might be ignored"[..]),
                    }
                ))
            );
            let response_ok = b"Ok\r\n";
            assert_eq!(
                response_oknobye(response_ok),
                Ok((
                    &b""[..],
                    ManageSieveResponse::Ok {
                        code: None,
                        message: None,
                    }
                ))
            );

            let response_nobye = b"No (NONEXISTENT) \"There is no script by that name\"\r\n";
            assert_eq!(
                response_oknobye(response_nobye),
                Ok((
                    &b""[..],
                    ManageSieveResponse::NoBye {
                        code: Some(&b"NONEXISTENT"[..]),
                        message: Some(&b"There is no script by that name"[..]),
                    }
                ))
            );
            let response_nobye = b"No (NONEXISTENT) {31}\r\nThere is no script by that name\r\n";
            assert_eq!(
                response_oknobye(response_nobye),
                Ok((
                    &b""[..],
                    ManageSieveResponse::NoBye {
                        code: Some(&b"NONEXISTENT"[..]),
                        message: Some(&b"There is no script by that name"[..]),
                    }
                ))
            );

            let response_nobye = b"No\r\n";
            assert_eq!(
                response_oknobye(response_nobye),
                Ok((
                    &b""[..],
                    ManageSieveResponse::NoBye {
                        code: None,
                        message: None,
                    }
                ))
            );
        }
    }
}
