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

use std::sync::Arc;

use imap_codec::imap_types::{command::CommandBody, fetch::MessageDataItemName};
use imap_types::fetch::MessageDataItem;

use crate::{
    backends::prelude::*,
    error::{Error, ErrorKind, Result},
    imap::{connection::ConnectionMutex, UIDStore, UID},
};

/// Fetch a [`UID`] as bytes.
#[derive(Clone, Debug)]
pub struct ImapOp {
    uid: UID,
    mailbox_hash: MailboxHash,
    connection: Arc<ConnectionMutex>,
    uid_store: Arc<UIDStore>,
}

impl ImapOp {
    pub fn new(
        uid: UID,
        mailbox_hash: MailboxHash,
        connection: Arc<ConnectionMutex>,
        uid_store: Arc<UIDStore>,
    ) -> Self {
        Self {
            uid,
            connection,
            mailbox_hash,
            uid_store,
        }
    }

    pub async fn fetch(self) -> Result<Vec<u8>> {
        let mut use_body = false;
        let body = loop {
            {
                let mut conn = self.connection.lock().await?;
                conn.connect().await?;
                conn.examine_mailbox(self.mailbox_hash, false).await?;
                let tag = conn
                    .send_command(CommandBody::fetch(
                        self.uid,
                        vec![if use_body {
                            MessageDataItemName::BodyExt {
                                section: None,
                                partial: None,
                                peek: false,
                            }
                        } else {
                            MessageDataItemName::Rfc822
                        }],
                        true,
                    )?)
                    .await?;
                conn.read_response(tag)
                    .await?
                    .chain_err_kind(ErrorKind::None)?;
            }
            let data_items_lck = self.uid_store.data_items.lock().unwrap();
            let Some(data_items) = data_items_lck.get(&(self.mailbox_hash, self.uid)) else {
                return Err(Error::new("Not found")
                    .set_summary(format!("Message with UID {} was not found.", self.uid))
                    .set_kind(ErrorKind::NotFound));
            };
            let body = if use_body {
                let Some(MessageDataItem::BodyExt { data, .. }) = data_items.iter().find(|i| {
                    matches!(
                        i,
                        MessageDataItem::BodyExt {
                            section: None,
                            origin: None,
                            ..
                        }
                    )
                }) else {
                    // https://datatracker.ietf.org/doc/html/rfc3501#section-6.4.8:
                    //
                    // A non-existent unique identifier is ignored without any error message
                    // generated. Thus, it is possible for a UID FETCH command to return an OK
                    // without any data or a UID COPY or UID STORE to return an OK without
                    // performing any operations.
                    return Err(Error::new("Not found")
                        .set_summary(format!("Message with UID {} was not found.", self.uid))
                        .set_kind(ErrorKind::NotFound));
                };

                data.0
                    .as_ref()
                    .map(|istring| istring.as_ref().to_vec())
                    .unwrap_or_default()
            } else {
                let Some(MessageDataItem::Rfc822(body)) = data_items
                    .iter()
                    .find(|i| matches!(i, MessageDataItem::Rfc822(_)))
                else {
                    use_body = true;
                    continue;
                };
                body.0
                    .as_ref()
                    .map(|istring| istring.as_ref().to_vec())
                    .unwrap_or_default()
            };
            break body;
        };
        let mut bytes_cache = self.uid_store.byte_cache.lock()?;
        let cache = bytes_cache
            .entry((self.mailbox_hash, self.uid))
            .or_default();
        *cache = body.clone();
        Ok(body)
    }

    pub async fn as_bytes(&self) -> Result<Vec<u8>> {
        let exists_in_cache = {
            self.uid_store
                .byte_cache
                .lock()?
                .contains_key(&(self.mailbox_hash, self.uid))
        };
        if !exists_in_cache {
            return self.clone().fetch().await;
        }
        let mut bytes_cache = self.uid_store.byte_cache.lock()?;
        let cache = bytes_cache
            .entry((self.mailbox_hash, self.uid))
            .or_default();
        let ret = cache.clone();
        Ok(ret)
    }
}
