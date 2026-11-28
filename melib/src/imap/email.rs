//
// meli
//
// Copyright 2017 Emmanouil Pitsidianakis <manos@pitsidianak.is>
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

//! IMAP-specific tools for [`Envelope`] metadata handling.

use std::{
    borrow::Cow,
    collections::VecDeque,
    hash::{DefaultHasher, Hasher as _},
};

use imap_codec::{
    imap_types,
    imap_types::{
        body::BodyStructure,
        core::{AString, Atom, Vec1},
        fetch::{MacroOrMessageDataItemNames, MessageDataItemName, Section},
    },
};
use imap_types::{
    body::{Disposition, SinglePartExtensionData},
    core::{IString, NString},
    flag::{Flag as ImapCodecFlag, FlagFetch},
};
use smallvec::SmallVec;

use crate::{
    backends::TagHash,
    email::{address::Address, headers::HeaderName, Envelope, EnvelopeHash, Flag},
    imap::{UIDStore, UID},
};

// [ref:TODO]: (#222) Make this `const` as soon as it is possible.
pub fn common_data_items() -> MacroOrMessageDataItemNames<'static> {
    MacroOrMessageDataItemNames::MessageDataItemNames(vec![
        MessageDataItemName::Uid,
        MessageDataItemName::Flags,
        MessageDataItemName::Envelope,
        MessageDataItemName::BodyExt {
            section: Some(Section::HeaderFields(
                None,
                Vec1::from(AString::from(Atom::unvalidated("REFERENCES"))),
            )),
            partial: None,
            peek: true,
        },
        MessageDataItemName::BodyStructure,
    ])
}

/// Convert [`Flag`] into a list of [`imap_codec::imap_types::flag::Flag`].
///
/// The conversions are:
///
/// - [`Flag::REPLIED`](crate::email::Flag::REPLIED) to
///   [`imap_codec::imap_types::flag::Flag::Answered`].
/// - [`Flag::SEEN`](crate::email::Flag::SEEN) to
///   [`imap_codec::imap_types::flag::Flag::Seen`].
/// - [`Flag::TRASHED`](crate::email::Flag::TRASHED) to
///   [`imap_codec::imap_types::flag::Flag::Deleted`].
/// - [`Flag::DRAFT`](crate::email::Flag::DRAFT) to
///   [`imap_codec::imap_types::flag::Flag::Draft`].
/// - [`Flag::FLAGGED`](crate::email::Flag::FLAGGED) to
///   [`imap_codec::imap_types::flag::Flag::Flagged`].
impl<'a> From<crate::email::Flag> for Vec<ImapCodecFlag<'a>> {
    fn from(val: crate::email::Flag) -> Self {
        let mut flags = vec![];

        // Ignore PASSED, it comes from http://cr.yp.to/proto/maildir.html and is not
        // meaningful in IMAP.

        if val.is_replied() {
            flags.push(ImapCodecFlag::Answered);
        }

        if val.is_seen() {
            flags.push(ImapCodecFlag::Seen);
        }

        if val.is_trashed() {
            flags.push(ImapCodecFlag::Deleted);
        }

        if val.is_draft() {
            flags.push(ImapCodecFlag::Draft);
        }

        if val.is_flagged() {
            flags.push(ImapCodecFlag::Flagged);
        }

        flags
    }
}

pub fn generate_envelope_hash(mailbox_path: &str, uid: &UID) -> EnvelopeHash {
    let mut h = DefaultHasher::new();
    h.write_usize(uid.get() as usize);
    h.write(mailbox_path.as_bytes());
    EnvelopeHash(h.finish())
}

fn decode_mime<'a, 'b: 'a>(val: &'b IString<'a>) -> Cow<'b, [u8]> {
    let val = val.as_ref();
    if let Ok((&[], decoded)) = crate::email::parser::encodings::phrase(val, false) {
        Cow::Owned(decoded)
    } else {
        Cow::Borrowed(val)
    }
}

struct AddressIterator<'a, 'b> {
    slice: core::slice::Iter<'a, imap_types::envelope::Address<'b>>,
    inside_group: Option<(Cow<'a, [u8]>, Vec<Address>)>,
}

impl<'a, 'b> AddressIterator<'a, 'b> {
    fn new(slice: &'a [imap_types::envelope::Address<'b>]) -> Self {
        Self {
            slice: slice.iter(),
            inside_group: None,
        }
    }
}

impl<'a, 'b> Iterator for AddressIterator<'a, 'b> {
    type Item = Address;

    fn next(&mut self) -> Option<Self::Item> {
        use crate::email::address::{GroupAddress, MailboxAddress};

        loop {
            let a = self.slice.next()?;
            if let Some((group_name, mut addrs)) = self.inside_group.take() {
                if a.mailbox.0.is_none() {
                    // NIL indicates end of [RFC-2822] group
                    return Some(Address::Group(GroupAddress {
                        display_name: String::from_utf8_lossy(group_name.as_ref())
                            .to_string()
                            .into(),
                        mailbox_list: addrs,
                    }));
                } else {
                    addrs.push(Address::Mailbox(MailboxAddress {
                        display_name: a
                            .name
                            .0
                            .as_ref()
                            .map(decode_mime)
                            .map(|n| String::from_utf8_lossy(n.as_ref()).to_string().into()),
                        address_spec: if let (Some(mailbox), Some(host)) = (
                            a.mailbox.0.as_ref().map(decode_mime),
                            a.host.0.as_ref().map(decode_mime),
                        ) {
                            format!(
                                "{mailbox}@{host}",
                                mailbox = String::from_utf8_lossy(mailbox.as_ref()),
                                host = String::from_utf8_lossy(host.as_ref())
                            )
                            .into()
                        } else {
                            String::new().into()
                        },
                    }));
                    self.inside_group = Some((group_name, addrs));
                }
            } else {
                if let (Some(group_name), None) = (
                    a.mailbox.0.as_ref().map(decode_mime),
                    a.host.0.as_ref().map(decode_mime),
                ) {
                    self.inside_group = Some((group_name, vec![]));
                    continue;
                } else {
                    return Some(Address::Mailbox(MailboxAddress {
                        display_name: a
                            .name
                            .0
                            .as_ref()
                            .map(decode_mime)
                            .map(|n| String::from_utf8_lossy(n.as_ref()).to_string().into()),
                        address_spec: if let (Some(mailbox), Some(host)) = (
                            a.mailbox.0.as_ref().map(decode_mime),
                            a.host.0.as_ref().map(decode_mime),
                        ) {
                            format!(
                                "{mailbox}@{host}",
                                mailbox = String::from_utf8_lossy(mailbox.as_ref()),
                                host = String::from_utf8_lossy(host.as_ref())
                            )
                            .into()
                        } else {
                            String::new().into()
                        },
                    }));
                }
            }
        }
    }
}

impl<'a> From<&imap_types::envelope::Envelope<'a>> for Envelope {
    fn from(env_item: &imap_types::envelope::Envelope<'a>) -> Self {
        let mut env = Self::new(EnvelopeHash::default());
        if let Some(date) = env_item.date.0.as_ref().map(decode_mime) {
            env.set_date(date.as_ref());
            if let Ok(d) = crate::email::parser::dates::rfc5322_date(date.as_ref()) {
                env.set_datetime(d);
            }
            env.other_headers_mut().insert(
                HeaderName::DATE,
                String::from_utf8_lossy(date.as_ref()).to_string(),
            );
        }
        if let Some(subject) = env_item.subject.0.as_ref().map(decode_mime) {
            env.other_headers_mut().insert(
                HeaderName::SUBJECT,
                String::from_utf8_lossy(subject.as_ref()).to_string(),
            );
            env.set_subject(subject.into_owned());
        }
        if let Some(in_reply_to) = &env_item.in_reply_to.0.as_ref().map(decode_mime) {
            env.set_in_reply_to(in_reply_to.as_ref());
            if let Some(in_reply_to) = env.in_reply_to().map(|r| r.as_ref().clone()) {
                env.push_references(&in_reply_to);
            }
        }

        if let Some(message_id) = &env_item.message_id.0 {
            env.set_message_id(message_id.as_ref());
        }
        let from: SmallVec<[Address; 1]> = AddressIterator::new(&env_item.from).collect();
        if !from.is_empty() {
            env.other_headers_mut()
                .insert(HeaderName::FROM, Address::display_slice(&from, None));
            env.set_from(from);
        }
        let to: SmallVec<[Address; 1]> = AddressIterator::new(&env_item.to).collect();
        if !to.is_empty() {
            env.other_headers_mut()
                .insert(HeaderName::TO, Address::display_slice(&to, None));
            env.set_to(to);
        }
        let cc: SmallVec<[Address; 1]> = AddressIterator::new(&env_item.cc).collect();
        if !cc.is_empty() {
            env.other_headers_mut()
                .insert(HeaderName::CC, Address::display_slice(&cc, None));
            env.set_cc(cc);
        }
        let bcc: SmallVec<[Address; 1]> = AddressIterator::new(&env_item.bcc).collect();

        if !bcc.is_empty() {
            env.set_bcc(bcc.to_vec());
            env.other_headers_mut()
                .insert(HeaderName::BCC, Address::display_slice(&bcc, None));
        }
        env
    }
}

impl Envelope {
    pub fn set_flags_from_fetch(
        &mut self,
        flags: &[FlagFetch<'_>],
        uid_store: &UIDStore,
    ) -> Option<(Flag, Vec<String>)> {
        let mut new_flags = Flag::empty();

        let mut changed = false;

        for flag in flags {
            match flag {
                FlagFetch::Flag(flag) => match flag {
                    ImapCodecFlag::Answered => {
                        new_flags.set(Flag::REPLIED, true);
                    }
                    ImapCodecFlag::Deleted => {
                        new_flags.set(Flag::TRASHED, true);
                    }
                    ImapCodecFlag::Draft => {
                        new_flags.set(Flag::DRAFT, true);
                    }
                    ImapCodecFlag::Flagged => {
                        new_flags.set(Flag::FLAGGED, true);
                    }
                    ImapCodecFlag::Seen => {
                        new_flags.set(Flag::SEEN, true);
                    }
                    ImapCodecFlag::Extension(_) => {}
                    ImapCodecFlag::Keyword(atom) => {
                        let hash = TagHash::from_bytes(atom.inner().as_bytes());
                        if !self.tags().contains(&hash) {
                            changed = true;

                            uid_store
                                .collection
                                .tag_index
                                .write()
                                .unwrap()
                                .entry(hash)
                                .or_insert_with(|| atom.inner().to_string());
                            self.tags_mut().insert(hash);
                        }
                    }
                },
                FlagFetch::Recent => {}
            }
        }
        if self.flags != new_flags {
            self.flags = new_flags;
            changed = true;
        }

        if changed {
            let tag_lck = uid_store.collection.tag_index.read().unwrap();
            Some((
                new_flags,
                self.tags()
                    .iter()
                    .filter_map(|h| tag_lck.get(h).cloned())
                    .collect(),
            ))
        } else {
            None
        }
    }

    pub fn set_references_from_fetch(
        &mut self,
        field_names: &[AString<'_>],
        data: &NString<'_>,
    ) -> bool {
        if std::convert::TryInto::<&[_; 1]>::try_into(field_names)
            .ok()
            .and_then(|slice| slice.first())
            == Some(&AString::from(Atom::unvalidated("REFERENCES")))
        {
            if let Some(value) = data.0.as_ref().map(decode_mime) {
                if let Ok((_, (_, v))) = crate::email::parser::headers::header(&value) {
                    self.set_references(v);
                }
            }
            return true;
        }
        false
    }

    pub fn set_has_attachments_from_fetch(&mut self, bodystructure: &BodyStructure<'_>) -> bool {
        #[inline]
        fn bodystructure_has_attachments(bodystructure: &BodyStructure<'_>) -> bool {
            fn is_disposition_attachment(d: &Disposition<'_>) -> bool {
                matches!(d.disposition, Some((ref d, _)) if d.as_ref().eq_ignore_ascii_case(b"ATTACHMENT"))
            }

            let mut stack = VecDeque::new();
            stack.push_back(bodystructure);
            while let Some(bodystructure) = stack.pop_front() {
                match bodystructure {
                    BodyStructure::Single {
                        body: imap_types::body::Body { specific, .. },
                        extension_data,
                    } => {
                        if let Some(SinglePartExtensionData {
                            md5: _,
                            tail: Some(d),
                        }) = extension_data
                        {
                            if is_disposition_attachment(d) {
                                return true;
                            }
                        }
                        if let imap_types::body::SpecificFields::Message {
                            body_structure, ..
                        } = specific
                        {
                            stack.push_back(body_structure);
                        }
                    }
                    BodyStructure::Multi {
                        bodies,
                        subtype: _,
                        extension_data,
                    } => {
                        if extension_data
                            .as_ref()
                            .and_then(|d| d.tail.as_ref())
                            .map(is_disposition_attachment)
                            .unwrap_or(false)
                        {
                            return true;
                        }
                        stack.extend(bodies.as_ref().iter());
                    }
                }
            }

            false
        }

        let has_attachments = bodystructure_has_attachments(bodystructure);
        self.has_attachments = has_attachments;
        has_attachments
    }
}

#[cfg(test)]
mod tests {
    use imap_types::{
        body::{
            BasicFields, Body, BodyStructure, Disposition, Language, Location,
            MultiPartExtensionData, SinglePartExtensionData, SpecificFields,
        },
        core::{IString, NString, Quoted},
    };

    use crate::email::{Envelope, EnvelopeHash};

    #[test]
    fn set_has_attachments_from_data_items() {
        let mut env = Envelope::new(EnvelopeHash(0));

        // single, no attachment
        assert!(!env.set_has_attachments_from_fetch(&BodyStructure::Single {
            body: Body {
                basic: BasicFields {
                    parameter_list: vec![],
                    id: NString(None),
                    description: NString(None),
                    content_transfer_encoding: IString::Quoted(Quoted::unvalidated("8bit")),
                    size: 108,
                },
                specific: SpecificFields::Text {
                    subtype: IString::Quoted(Quoted::unvalidated("plain")),
                    number_of_lines: 5,
                },
            },
            extension_data: None,
        }));
        // single, inline attachment
        assert!(!env.set_has_attachments_from_fetch(&BodyStructure::Single {
            body: Body {
                basic: BasicFields {
                    parameter_list: vec![],
                    id: NString(None),
                    description: NString(None),
                    content_transfer_encoding: IString::Quoted(Quoted::unvalidated("8bit")),
                    size: 108,
                },
                specific: SpecificFields::Text {
                    subtype: IString::Quoted(Quoted::unvalidated("plain")),
                    number_of_lines: 5,
                },
            },
            extension_data: Some(SinglePartExtensionData {
                md5: NString(None),
                tail: Some(Disposition {
                    disposition: Some((IString::Quoted(Quoted::unvalidated("inline")), vec![])),
                    tail: None,
                }),
            }),
        }));
        // single, attachment
        assert!(env.set_has_attachments_from_fetch(&BodyStructure::Single {
            body: Body {
                basic: BasicFields {
                    parameter_list: vec![],
                    id: NString(None),
                    description: NString(None),
                    content_transfer_encoding: IString::Quoted(Quoted::unvalidated("8bit")),
                    size: 108,
                },
                specific: SpecificFields::Text {
                    subtype: IString::Quoted(Quoted::unvalidated("plain")),
                    number_of_lines: 5,
                },
            },
            extension_data: Some(SinglePartExtensionData {
                md5: NString(None),
                tail: Some(Disposition {
                    disposition: Some((IString::Quoted(Quoted::unvalidated("attachment")), vec![])),
                    tail: Some(Language {
                        language: vec![],
                        tail: Some(Location {
                            location: NString(None),
                            extensions: vec![],
                        }),
                    }),
                }),
            }),
        }));
        // multi, one nested single attachment
        assert!(env.set_has_attachments_from_fetch(&BodyStructure::Multi {
            bodies: vec![
                BodyStructure::Single {
                    body: Body {
                        basic: BasicFields {
                            parameter_list: vec![
                                (
                                    IString::Quoted(Quoted::unvalidated("charset")),
                                    IString::Quoted(Quoted::unvalidated("utf-8")),
                                ),
                                (
                                    IString::Quoted(Quoted::unvalidated("format")),
                                    IString::Quoted(Quoted::unvalidated("flowed")),
                                ),
                            ],
                            id: NString(None),
                            description: NString(None),
                            content_transfer_encoding: IString::Quoted(Quoted::unvalidated("8bit")),
                            size: 108,
                        },
                        specific: SpecificFields::Text {
                            subtype: IString::Quoted(Quoted::unvalidated("plain")),
                            number_of_lines: 5,
                        },
                    },
                    extension_data: Some(SinglePartExtensionData {
                        md5: NString(None),
                        tail: Some(Disposition {
                            disposition: None,
                            tail: Some(Language {
                                language: vec![],
                                tail: Some(Location {
                                    location: NString(None),
                                    extensions: vec![],
                                }),
                            }),
                        }),
                    }),
                },
                BodyStructure::Single {
                    body: Body {
                        basic: BasicFields {
                            parameter_list: vec![],
                            id: NString(None),
                            description: NString(None),
                            content_transfer_encoding: IString::Quoted(Quoted::unvalidated(
                                "base64"
                            )),
                            size: 809532,
                        },
                        specific: SpecificFields::Basic {
                            r#type: IString::Quoted(Quoted::unvalidated("application")),
                            subtype: IString::Quoted(Quoted::unvalidated("octet-stream")),
                        },
                    },
                    extension_data: Some(SinglePartExtensionData {
                        md5: NString(None),
                        tail: Some(Disposition {
                            disposition: Some((
                                IString::Quoted(Quoted::unvalidated("attachment")),
                                vec![],
                            )),
                            tail: Some(Language {
                                language: vec![],
                                tail: Some(Location {
                                    location: NString(None),
                                    extensions: vec![],
                                }),
                            }),
                        }),
                    }),
                },
            ]
            .try_into()
            .unwrap(),
            subtype: IString::Quoted(Quoted::unvalidated("mixed")),
            extension_data: Some(MultiPartExtensionData {
                parameter_list: vec![
                    (
                        IString::Quoted(Quoted::unvalidated("charset")),
                        IString::Quoted(Quoted::unvalidated("utf-8")),
                    ),
                    (
                        IString::Quoted(Quoted::unvalidated("boundary")),
                        IString::Quoted(Quoted::unvalidated(
                            "bzz_bzz__bzz__n17lfb14s98l5ipi11n4te12pfd5eczma",
                        )),
                    ),
                ],
                tail: Some(Disposition {
                    disposition: None,
                    tail: Some(Language {
                        language: vec![],
                        tail: Some(Location {
                            location: NString(None),
                            extensions: vec![],
                        }),
                    }),
                }),
            }),
        }));
        // multi, one nested inline attachment
        assert!(!env.set_has_attachments_from_fetch(&BodyStructure::Multi {
            bodies: vec![
                BodyStructure::Single {
                    body: Body {
                        basic: BasicFields {
                            parameter_list: vec![
                                (
                                    IString::Quoted(Quoted::unvalidated("charset")),
                                    IString::Quoted(Quoted::unvalidated("utf-8")),
                                ),
                                (
                                    IString::Quoted(Quoted::unvalidated("format")),
                                    IString::Quoted(Quoted::unvalidated("flowed")),
                                ),
                            ],
                            id: NString(None),
                            description: NString(None),
                            content_transfer_encoding: IString::Quoted(Quoted::unvalidated("8bit")),
                            size: 108,
                        },
                        specific: SpecificFields::Text {
                            subtype: IString::Quoted(Quoted::unvalidated("plain")),
                            number_of_lines: 5,
                        },
                    },
                    extension_data: Some(SinglePartExtensionData {
                        md5: NString(None),
                        tail: Some(Disposition {
                            disposition: None,
                            tail: Some(Language {
                                language: vec![],
                                tail: Some(Location {
                                    location: NString(None),
                                    extensions: vec![],
                                }),
                            }),
                        }),
                    }),
                },
                BodyStructure::Single {
                    body: Body {
                        basic: BasicFields {
                            parameter_list: vec![],
                            id: NString(None),
                            description: NString(None),
                            content_transfer_encoding: IString::Quoted(Quoted::unvalidated(
                                "base64"
                            )),
                            size: 809532,
                        },
                        specific: SpecificFields::Basic {
                            r#type: IString::Quoted(Quoted::unvalidated("application")),
                            subtype: IString::Quoted(Quoted::unvalidated("octet-stream")),
                        },
                    },
                    extension_data: Some(SinglePartExtensionData {
                        md5: NString(None),
                        tail: Some(Disposition {
                            disposition: Some((
                                IString::Quoted(Quoted::unvalidated("inline")),
                                vec![],
                            )),
                            tail: Some(Language {
                                language: vec![],
                                tail: Some(Location {
                                    location: NString(None),
                                    extensions: vec![],
                                }),
                            }),
                        }),
                    }),
                },
            ]
            .try_into()
            .unwrap(),
            subtype: IString::Quoted(Quoted::unvalidated("mixed")),
            extension_data: Some(MultiPartExtensionData {
                parameter_list: vec![
                    (
                        IString::Quoted(Quoted::unvalidated("charset")),
                        IString::Quoted(Quoted::unvalidated("utf-8")),
                    ),
                    (
                        IString::Quoted(Quoted::unvalidated("boundary")),
                        IString::Quoted(Quoted::unvalidated(
                            "bzz_bzz__bzz__n17lfb14s98l5ipi11n4te12pfd5eczma",
                        )),
                    ),
                ],
                tail: Some(Disposition {
                    disposition: None,
                    tail: Some(Language {
                        language: vec![],
                        tail: Some(Location {
                            location: NString(None),
                            extensions: vec![],
                        }),
                    }),
                }),
            }),
        }));
        // multi, with a multi part with one nested attachment
        assert!(env.set_has_attachments_from_fetch(&BodyStructure::Multi {
            bodies: vec![BodyStructure::Multi {
                bodies: vec![BodyStructure::Single {
                    body: Body {
                        basic: BasicFields {
                            parameter_list: vec![],
                            id: NString(None),
                            description: NString(None),
                            content_transfer_encoding: IString::Quoted(Quoted::unvalidated(
                                "base64"
                            )),
                            size: 809532,
                        },
                        specific: SpecificFields::Basic {
                            r#type: IString::Quoted(Quoted::unvalidated("application")),
                            subtype: IString::Quoted(Quoted::unvalidated("octet-stream")),
                        },
                    },
                    extension_data: Some(SinglePartExtensionData {
                        md5: NString(None),
                        tail: Some(Disposition {
                            disposition: Some((
                                IString::Quoted(Quoted::unvalidated("ATTACHMENT")),
                                vec![],
                            )),
                            tail: Some(Language {
                                language: vec![],
                                tail: Some(Location {
                                    location: NString(None),
                                    extensions: vec![],
                                }),
                            }),
                        }),
                    }),
                },]
                .try_into()
                .unwrap(),
                subtype: IString::Quoted(Quoted::unvalidated("mixed")),
                extension_data: Some(MultiPartExtensionData {
                    parameter_list: vec![
                        (
                            IString::Quoted(Quoted::unvalidated("charset")),
                            IString::Quoted(Quoted::unvalidated("utf-8")),
                        ),
                        (
                            IString::Quoted(Quoted::unvalidated("boundary")),
                            IString::Quoted(Quoted::unvalidated(
                                "bzz_bzz__bzz__n17lfb14s98l5ipi11n4te12pfd5eczma2",
                            )),
                        ),
                    ],
                    tail: Some(Disposition {
                        disposition: None,
                        tail: Some(Language {
                            language: vec![],
                            tail: Some(Location {
                                location: NString(None),
                                extensions: vec![],
                            }),
                        }),
                    }),
                }),
            }]
            .try_into()
            .unwrap(),
            subtype: IString::Quoted(Quoted::unvalidated("mixed")),
            extension_data: Some(MultiPartExtensionData {
                parameter_list: vec![
                    (
                        IString::Quoted(Quoted::unvalidated("charset")),
                        IString::Quoted(Quoted::unvalidated("utf-8")),
                    ),
                    (
                        IString::Quoted(Quoted::unvalidated("boundary")),
                        IString::Quoted(Quoted::unvalidated(
                            "bzz_bzz__bzz__n17lfb14s98l5ipi11n4te12pfd5eczma",
                        )),
                    ),
                ],
                tail: None,
            }),
        }));
        assert!(env.set_has_attachments_from_fetch(&BodyStructure::Single {
            body: Body {
                basic: BasicFields {
                    parameter_list: vec![],
                    id: NString(None),
                    description: NString(None),
                    content_transfer_encoding: IString::Quoted(Quoted::unvalidated("7BIT")),
                    size: 7733,
                },
                specific: SpecificFields::Message {
                    envelope: Box::new(imap_types::envelope::Envelope {
                        date: NString(Some(IString::Quoted(Quoted::unvalidated(
                            "Sun, 28 Sep 2025 00:00:00 +0100"
                        )))),
                        subject: NString(None),
                        from: vec![],
                        sender: vec![],
                        reply_to: vec![],
                        to: vec![],
                        cc: vec![],
                        bcc: vec![],
                        in_reply_to: NString(None),
                        message_id: NString(None),
                    }),
                    body_structure: Box::new(BodyStructure::Multi {
                        bodies: vec![BodyStructure::Single {
                            body: Body {
                                basic: BasicFields {
                                    parameter_list: vec![(
                                        IString::Quoted(Quoted::unvalidated("CHARSET")),
                                        IString::Quoted(Quoted::unvalidated("us-ascii")),
                                    ),],
                                    id: NString(None),
                                    description: NString(None),
                                    content_transfer_encoding: IString::Quoted(
                                        Quoted::unvalidated("7BIT"),
                                    ),
                                    size: 2372,
                                },
                                specific: SpecificFields::Text {
                                    subtype: IString::Quoted(Quoted::unvalidated("X-DIFF")),
                                    number_of_lines: 61,
                                },
                            },
                            extension_data: Some(SinglePartExtensionData {
                                md5: NString(None),
                                tail: Some(Disposition {
                                    disposition: Some((
                                        IString::Quoted(Quoted::unvalidated("ATTACHMENT")),
                                        vec![(
                                            IString::Quoted(Quoted::unvalidated("FILENAME")),
                                            IString::Quoted(Quoted::unvalidated("0001-_.patch")),
                                        ),],
                                    )),
                                    tail: Some(Language {
                                        language: vec![],
                                        tail: Some(Location {
                                            location: NString(None),
                                            extensions: vec![],
                                        }),
                                    }),
                                }),
                            }),
                        },]
                        .try_into()
                        .unwrap(),
                        subtype: IString::Quoted(Quoted::unvalidated("MIXED")),
                        extension_data: Some(MultiPartExtensionData {
                            parameter_list: vec![(
                                IString::Quoted(Quoted::unvalidated("BOUNDARY")),
                                IString::Quoted(Quoted::unvalidated("________________")),
                            ),],
                            tail: Some(Disposition {
                                disposition: Some((
                                    IString::Quoted(Quoted::unvalidated("INLINE")),
                                    vec![],
                                )),
                                tail: Some(Language {
                                    language: vec![],
                                    tail: Some(Location {
                                        location: NString(None),
                                        extensions: vec![],
                                    }),
                                }),
                            }),
                        }),
                    }),
                    number_of_lines: 180,
                },
            },
            extension_data: Some(SinglePartExtensionData {
                md5: NString(None),
                tail: Some(Disposition {
                    disposition: Some((IString::Quoted(Quoted::unvalidated("INLINE")), vec![])),
                    tail: Some(Language {
                        language: vec![],
                        tail: Some(Location {
                            location: NString(None),
                            extensions: vec![],
                        }),
                    }),
                }),
            }),
        }));
    }
}
