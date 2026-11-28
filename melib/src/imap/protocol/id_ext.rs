//
// meli
//
// Copyright 2024 Emmanouil Pitsidianakis <manos@pitsidianak.is>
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

//! # Parsing `ID` extension command queries and responses
//!
//! This module provides a parsing function for the parameter list of the `ID`
//! command arguments and the `ID` command response.
//!
//! The `ID` extension is defined in [RFC2971](https://datatracker.ietf.org/doc/rfc2971/).

use indexmap::IndexMap;

use crate::error::{Error, ErrorKind, Result};

#[derive(Clone, Debug, Default, Eq, PartialEq, Serialize)]
pub struct IDResponse {
    #[serde(skip_serializing_if = "Option::is_none")]
    /// Name of the program
    pub name: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    /// Version number of the program
    pub version: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    /// Name of the operating system
    pub os: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    /// Version of the operating system
    pub os_version: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    /// Vendor of the client/server
    pub vendor: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    /// URL to contact for support
    pub support_url: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    /// Postal address of contact/vendor
    pub address: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    /// Date program was released, specified as a date-time in `IMAP4rev1`
    pub date: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    /// Command used to start the program
    pub command: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    /// Arguments supplied on the command line, if any if any
    pub arguments: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    /// Description of environment, i.e., UNIX environment variables or Windows
    /// registry settings
    pub environment: Option<String>,
    #[serde(skip_serializing_if = "IndexMap::is_empty")]
    pub extra: IndexMap<String, Option<String>>,
}

pub fn id_ext_response(
    parameters: &[(imap_types::core::IString<'_>, imap_types::core::NString<'_>)],
) -> Result<Option<IDResponse>> {
    let mut retval = IDResponse::default();
    let mut hits = 0;
    // Implementations MUST NOT send more than 30 field-value pairs.
    for (field, value) in parameters.iter().take(30) {
        // Strings are not case-sensitive.
        if field.as_ref().len() > 30 {
            return Err(Error::new(format!(
                "ID Field strings MUST NOT be longer than 30 octets. Got: {} bytes",
                field.as_ref().len()
            ))
            .set_kind(ErrorKind::ProtocolError));
        }

        let mut field = String::from_utf8_lossy(field.as_ref()).into_owned();
        field.make_ascii_lowercase();
        let value = if let Some(value) = &value.0 {
            // Value strings MUST NOT be longer than 1024 octets.
            if value.as_ref().len() > 1024 {
                return Err(Error::new(format!(
                    "ID parameter field value strings MUST NOT be longer than 1024 octets. Got {} \
                     bytes for {field:?}",
                    value.as_ref().len()
                ))
                .set_kind(ErrorKind::ProtocolError));
            }
            let value = String::from_utf8_lossy(value.as_ref()).into_owned();
            hits += 1;
            Some(value)
        } else {
            None
        };
        macro_rules! field_name {
            ($field:ident) => {{
                if retval.$field.is_some() {
                    // Implementations MUST NOT send the same field name more than once.
                    return Err(Error::new(format!(
                        "Repeated ID parameter field value: {:?}",
                        stringify!($field)
                    ))
                    .set_kind(ErrorKind::ProtocolError));
                }
                retval.$field = value;
            }};
        }
        match field.as_str() {
            "name" => field_name! { name },
            "version" => field_name! { version },
            "os" => field_name! { os },
            "os-version" => field_name! { os_version },
            "vendor" => field_name! { vendor },
            "support-url" => field_name! { support_url },
            "address" => field_name! { address },
            "date" => field_name! { date },
            "command" => field_name! { command },
            "arguments" => field_name! { arguments },
            "environment" => field_name! { environment },
            _ => {
                // Implementations MUST NOT send the same field name more than once.
                if retval.extra.contains_key(field.as_str()) {
                    return Err(Error::new(format!(
                        "Repeated ID parameter field value: {field:?}"
                    ))
                    .set_kind(ErrorKind::ProtocolError));
                }
                retval.extra.insert(field, value);
            }
        }
    }

    Ok(if hits == 0 && retval.extra.is_empty() {
        None
    } else {
        Some(retval)
    })
}

#[test]
fn test_imap_id_ext() {
    use imap_types::core::{Literal, NString};
    assert_eq!(
        id_ext_response(&[
            (
                Literal::unvalidated(b"name").into(),
                NString(Some(Literal::unvalidated(b"Cyrus".to_vec()).into())),
            ),
            (
                Literal::unvalidated(b"version").into(),
                NString(Some(Literal::unvalidated(b"1.5".to_vec()).into())),
            ),
            (
                Literal::unvalidated(b"os").into(),
                NString(Some(Literal::unvalidated(b"sunos".to_vec()).into())),
            ),
            (
                Literal::unvalidated(b"os-version").into(),
                NString(Some(Literal::unvalidated(b"5.5".to_vec()).into())),
            ),
            (
                Literal::unvalidated(b"support-url").into(),
                NString(Some(
                    Literal::unvalidated(b"mailto:cyrus-bugs+@andrew.cmu.edu".to_vec()).into()
                )),
            ),
        ])
        .unwrap(),
        Some(IDResponse {
            name: Some("Cyrus".to_string()),
            version: Some("1.5".to_string()),
            os: Some("sunos".to_string()),
            os_version: Some("5.5".to_string()),
            support_url: Some("mailto:cyrus-bugs+@andrew.cmu.edu".to_string()),
            ..Default::default()
        })
    );
    assert_eq!(id_ext_response(&[]).unwrap(), None);
    // assert_eq!(
    //     id_ext_response(br#" * ID ("name" "Cyrus" "version" NIL)"#).unwrap(),
    //     (
    //         b"".as_slice(),
    //         Some(IDResponse {
    //             name: Some("Cyrus".to_string()),
    //             ..Default::default()
    //         })
    //     )
    // );
    assert_eq!(
        id_ext_response(&[
            (
                Literal::unvalidated(b"name").into(),
                NString(Some(Literal::unvalidated(b"Cyrus".to_vec()).into())),
            ),
            (Literal::unvalidated(b"version").into(), NString(None),),
        ])
        .unwrap(),
        Some(IDResponse {
            name: Some("Cyrus".to_string()),
            ..Default::default()
        })
    );
    // assert_eq!(
    //     id_ext_response(br#" * ID ("foo" "Example" "bar" NIL "name" "Cyrus")"#).unwrap(),
    //     (
    //         b"".as_slice(),
    assert_eq!(
        id_ext_response(&[
            (
                Literal::unvalidated(b"foo").into(),
                NString(Some(Literal::unvalidated(b"Example".to_vec()).into())),
            ),
            (Literal::unvalidated(b"bar").into(), NString(None),),
            (
                Literal::unvalidated(b"name").into(),
                NString(Some(Literal::unvalidated(b"Cyrus".to_vec()).into())),
            ),
        ])
        .unwrap(),
        Some(IDResponse {
            name: Some("Cyrus".to_string()),
            extra: indexmap::indexmap! {
                "foo".to_string() => Some("Example".to_string()),
                "bar".to_string() => None,
            },
            ..Default::default()
        })
    );
    // Errors:
    assert_eq!(
        id_ext_response(&[
            (
                Literal::unvalidated(b"name").into(),
                NString(Some(Literal::unvalidated(b"Cyrus".to_vec()).into())),
            ),
            (Literal::unvalidated(b"name").into(), NString(None),),
        ])
        .unwrap_err()
        .to_string(),
        "Protocol error: Repeated ID parameter field value: \"name\""
    );
    assert_eq!(
        id_ext_response(&[(
            Literal::unvalidated(b"aktinochrysofaidrovrontolamprofengofotostolistos").into(),
            NString(None),
        ),])
        .unwrap_err()
        .to_string(),
        "Protocol error: ID Field strings MUST NOT be longer than 30 octets. Got: 48 bytes"
    );
    assert_eq!(
        id_ext_response(&[
            (
                Literal::unvalidated(b"song").into(),
                NString(Some(Literal::unvalidated(b"Sixteen Tons".to_vec()).into())),
            ),
            (
                Literal::unvalidated(b"lyrics").into(),
                NString(Some(
                    Literal::unvalidated(
                        b"Some people say a man is made out of mud
                            A poor man's made out of muscle and blood
                            Muscle and blood and skin and bones
                            A mind that's weak and a back that's strong
                            You load sixteen tons, what do you get?
                            Another day older and deeper in debt
                            Saint Peter, don't you call me 'cause I can't go
                            I owe my soul to the company store
                            I was born one morning when the sun didn't shine
                            I picked up my shovel and I walked to the mine
                            I loaded sixteen tons of number nine coal
                            And the straw boss said, \"Well, a-bless my soul\"
                            You load sixteen tons, what do you get?
                            Another day older and deeper in debt
                            Saint Peter, don't you call me 'cause I can't go
                            I owe my soul to the company store
                            I was born one morning, it was drizzling rain
                            Fighting and trouble are my middle name
                            I was raised in the canebrake by an old mama lion
                            Can't no high-toned woman make me walk the line
                            You load sixteen tons, what do you get?
                            Another day older and deeper in debt
                            Saint Peter, don't you call me 'cause I can't go
                            I owe my soul to the company store"
                            .to_vec()
                    )
                    .into()
                )),
            )
        ])
        .unwrap_err()
        .to_string(),
        "Protocol error: ID parameter field value strings MUST NOT be longer than 1024 octets. \
         Got 1660 bytes for \"lyrics\""
    );
}
