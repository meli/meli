/*
 * meli - melib crate.
 *
 * Copyright 2017-2020 Manos Pitsidianakis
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

use std::str::FromStr as _;

pub mod id_ext;
#[cfg(test)]
mod tests;

use nom::{
    bytes::complete::tag, character::complete::digit1, combinator::map_res, sequence::delimited,
};

use crate::{
    email::{parser::BytesExt as _, Flag},
    imap::{ImapNum, MailboxHash, MessageSequenceNumber, ModSequence, UID, UIDVALIDITY},
    utils::parsec::CRLF,
};

pub struct ImapLineIterator<'a> {
    slice: &'a [u8],
}

impl<'a> Iterator for ImapLineIterator<'a> {
    type Item = &'a [u8];

    fn next(&mut self) -> Option<&'a [u8]> {
        if self.slice.is_empty() {
            return None;
        }
        let mut i = 0;
        loop {
            // If we are in the middle of reading a literal but the buffer is not filled
            // yet, we should return None.
            let cur_slice = self.slice.get(i..)?;
            if let Some(pos) = cur_slice.find(CRLF) {
                // Skip literal continuation line
                if let Some(literal_start) = cur_slice[..pos].find(b"{") {
                    if let Ok((_, len)) =
                        delimited::<_, _, _, _, (&[u8], nom::error::ErrorKind), _, _, _>(
                            tag("{"),
                            map_res(digit1, |s| {
                                usize::from_str(unsafe { std::str::from_utf8_unchecked(s) })
                            }),
                            tag("}\r\n"),
                        )(&cur_slice[literal_start..])
                    {
                        i += pos + 2 + len;
                    } else {
                        i += literal_start + 1;
                    }
                    continue;
                }
                let ret = self.slice.get(..i + pos + 2).unwrap_or_default();
                self.slice = self.slice.get(i + pos + 2..).unwrap_or_default();
                return Some(ret);
            } else {
                let ret = self.slice;
                self.slice = self.slice.get(ret.len()..).unwrap_or_default();
                return Some(ret);
            }
        }
    }
}

pub trait ImapLineSplit {
    fn split_rn(&self) -> ImapLineIterator<'_>;
}

impl ImapLineSplit for [u8] {
    fn split_rn(&self) -> ImapLineIterator<'_> {
        ImapLineIterator { slice: self }
    }
}

impl ImapLineSplit for str {
    fn split_rn(&self) -> ImapLineIterator<'_> {
        ImapLineIterator {
            slice: self.as_bytes(),
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct SelectResponse {
    pub exists: u32,
    pub recent: u32,
    pub flags: (Flag, Vec<String>),
    pub first_unseen: Option<MessageSequenceNumber>,
    pub uidvalidity: Option<UIDVALIDITY>,
    pub uidnext: Option<UID>,
    /// A list of message flags that the client can change permanently. If this is missing, the
    /// client should assume that all flags can be changed permanently.
    pub permanentflags: Option<(Flag, Vec<String>)>,
    /// if `SELECT` returns `\*` we can set arbitrary flags permanently.
    pub can_create_flags: bool,
    pub read_only: bool,
    pub highestmodseq: Option<std::result::Result<ModSequence, ()>>,
}

impl SelectResponse {
    pub const fn empty() -> Self {
        Self {
            exists: 0,
            recent: 0,
            flags: (Flag::empty(), vec![]),
            first_unseen: None,
            uidvalidity: None,
            uidnext: None,
            permanentflags: None,
            can_create_flags: false,
            read_only: true,
            highestmodseq: None,
        }
    }
}

impl Default for SelectResponse {
    fn default() -> Self {
        Self::empty()
    }
}

/*
 *  Example: C: A142 SELECT INBOX
 *           S: * 172 EXISTS
 *           S: * 1 RECENT
 *           S: * OK [UNSEEN 12] Message 12 is first unseen
 *           S: * OK [UIDVALIDITY 3857529045] UIDs valid
 *           S: * OK [UIDNEXT 4392] Predicted next UID
 *           S: * FLAGS (\Answered \Flagged \Deleted \Seen \Draft)
 *           S: * OK [PERMANENTFLAGS (\Deleted \Seen \*)] Limited
 *           S: A142 OK [READ-WRITE] SELECT completed
 */

#[derive(Clone, Debug, Default)]
pub struct StatusResponse {
    pub mailbox: Option<MailboxHash>,
    pub messages: Option<ImapNum>,
    pub recent: Option<ImapNum>,
    pub uidnext: Option<UID>,
    pub uidvalidity: Option<UID>,
    pub unseen: Option<ImapNum>,
}
