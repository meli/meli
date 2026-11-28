/*
 * meli - imap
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

use std::convert::{TryFrom as _, TryInto as _};

use imap_codec::imap_types::{command::CommandBody, sequence::SequenceSet};

use crate::{
    backends::{BackendEvent, MailboxHash, RefreshEvent, RefreshEventKind::*},
    error::*,
    imap::{sync::cache::ImapCache as _, ImapConnection, UID},
};

impl ImapConnection {
    pub async fn process_exists(
        &mut self,
        mailbox_hash: MailboxHash,
        exists: u32,
    ) -> Result<Option<BackendEvent>> {
        let forward = self.state.forward_untagged_responses.is_some();

        if !forward {
            self.state.forward_untagged_responses = Some(vec![]);
        }

        self.examine_mailbox(mailbox_hash, false).await?;

        let previous_exists = {
            self.state
                .msn_index
                .entry(mailbox_hash)
                .or_default()
                .exists()
                .cloned()
        };
        imap_log!(
            trace,
            self,
            "exists {} previous_exists {:?}",
            exists,
            previous_exists
        );
        // > The EXISTS response reports the number of messages in the mailbox.
        // > This response occurs as a result of a SELECT or EXAMINE command and
        // > if the size of the mailbox changes (e.g., new messages).
        // > The update from the EXISTS response MUST be remembered by the client.
        // rfc9051 7.4.1. EXISTS Response
        if previous_exists.map(|v| v.get() > exists).unwrap_or(false) {
            let mut events = vec![];
            // We missed EXPUNGE responses.
            imap_log!(error, self, "We missed EXPUNGE responses.");
            let uids = self.create_uid_msn_cache(mailbox_hash).await?;
            let mut uid_events = vec![];
            {
                let mut mboxes = self.state.uid_store.mailboxes.lock().await;
                let deleted_uids_hashes = self
                    .state
                    .uid_store
                    .uid_index
                    .lock()
                    .unwrap()
                    .iter()
                    .filter(|((mbx, u), _)| *mbx == mailbox_hash && !uids.contains(u))
                    .map(|((_, uid), hash)| (*uid, *hash))
                    .collect::<Vec<(UID, crate::email::EnvelopeHash)>>();
                for (deleted_uid, deleted_hash) in deleted_uids_hashes {
                    self.state
                        .uid_store
                        .uid_index
                        .lock()
                        .unwrap()
                        .remove(&(mailbox_hash, deleted_uid));
                    {
                        if let Some(mbx) = mboxes.get_mut(&mailbox_hash) {
                            let mut counters = mbx.counters.lock().unwrap();
                            counters.total.remove(deleted_hash);
                            counters.unseen.remove(deleted_hash);
                        }
                    }
                    self.state
                        .uid_store
                        .hash_index
                        .lock()
                        .unwrap()
                        .remove(&deleted_hash);
                    uid_events.push((
                        deleted_uid,
                        RefreshEvent {
                            account_hash: self.state.uid_store.account_hash,
                            mailbox_hash,
                            kind: Remove(deleted_hash),
                        },
                    ));
                }
            }
            if let Err(err) = self
                .state
                .uid_store
                .update(mailbox_hash, &uid_events)
                .or_else(ignore_not_found)
            {
                log::error!(
                    "Could not update cache for mailbox_hash = {:?} uid, events = {:?}: err = {}",
                    mailbox_hash,
                    uid_events,
                    err
                );
            }
            for (_, ev) in uid_events {
                events.push(ev);
            }

            let lastseenuid = self
                .state
                .uid_store
                .lastseenuid
                .lock()
                .unwrap()
                .get(&mailbox_hash)
                .cloned();
            let sequence_set = if let Some(lastseenuid) = lastseenuid {
                SequenceSet::from(lastseenuid..)
            } else {
                SequenceSet::from(..)
            };
            let macro_or_item_names = crate::imap::email::common_data_items();
            let tag = self
                .send_command(CommandBody::Fetch {
                    sequence_set,
                    macro_or_item_names,
                    uid: true,
                    modifiers: vec![],
                })
                .await?;
            self.read_response(tag)
                .await?
                .chain_err_kind(ErrorKind::None)?;
            if !forward {
                events.extend(
                    self.state
                        .forward_untagged_responses
                        .take()
                        .unwrap_or_default(),
                );
            }
            return Ok(events.try_into().ok());
        } else if (previous_exists, exists) == (None, 0) {
            // Nothing to do.
            if !forward {
                self.state.forward_untagged_responses.take();
            }
        } else {
            let previous_exists = previous_exists.map(|p| p.get()).unwrap_or(0);
            let sequence_set = if previous_exists == exists || (previous_exists + 1) == exists {
                exists.try_into()?
            } else {
                SequenceSet::try_from((previous_exists + 1)..=exists)?
            };
            let macro_or_item_names = crate::imap::email::common_data_items();
            let tag = self
                .send_command(CommandBody::fetch(
                    sequence_set,
                    macro_or_item_names,
                    false,
                )?)
                .await?;
            self.read_response(tag)
                .await?
                .chain_err_kind(ErrorKind::None)?;
            if !forward {
                return Ok(self
                    .state
                    .forward_untagged_responses
                    .take()
                    .unwrap_or_default()
                    .try_into()
                    .ok());
            }
        }
        Ok(None)
    }
}
