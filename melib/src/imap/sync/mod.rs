/*
 * melib - IMAP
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

use std::collections::BTreeSet;

use imap_codec::imap_types::{
    command::{CommandBody, FetchModifier},
    fetch::{MacroOrMessageDataItemNames, MessageDataItemName},
    sequence::{SequenceSet, ONE},
};

use crate::{
    backends::{MailboxHash, RefreshEvent, RefreshEventKind},
    email::{Envelope, EnvelopeHash},
    error::{ErrorKind, Result, ResultIntoError as _},
    imap::{
        sync::cache::CachedState, ImapCache as _, ImapConnection, ModSequence, SelectResponse, UID,
    },
};

pub mod cache;
#[cfg(feature = "sqlite3")]
pub mod sqlite3_cache;

#[cfg(test)]
mod tests;

impl ImapConnection {
    pub async fn resync(
        &mut self,
        mailbox_hash: MailboxHash,
        cached_state: CachedState,
    ) -> Result<Option<Vec<Envelope>>> {
        let CachedState {
            cached_uidvalidity,
            lastseenuid,
            cached_highestmodseq,
        } = cached_state;
        let Some(Ok(cached_highestmodseq)) = cached_highestmodseq else {
            // No MODSEQ is available for __this__ mailbox, fallback to basic sync
            return self
                .resync_basic(mailbox_hash, cached_uidvalidity, lastseenuid)
                .await;
        };

        self.resync_condstore(
            mailbox_hash,
            cached_uidvalidity,
            lastseenuid,
            cached_highestmodseq,
        )
        .await
    }

    /// Re-sync IMAP state by following the strategy described in
    /// [RFC4549](https://datatracker.ietf.org/doc/rfc4549/) "Synchronization Operations for
    /// Disconnected IMAP4 Clients" Section 4.3. Details of "Normal"
    /// Synchronization of a Single Mailbox.
    pub async fn resync_basic(
        &mut self,
        mailbox_hash: MailboxHash,
        cached_uidvalidity: UID,
        lastseenuid: UID,
    ) -> Result<Option<Vec<Envelope>>> {
        // Plan:
        //
        // 1. Check UIDVALIDITY
        // 2. Discover New Messages and Changes to Old Messages (Section 4.3.1.) i. tag1
        //    UID FETCH <lastseenuid+1>:* <descriptors> (Create events are created from
        //    return value) ii. tag2 UID FETCH 1:<lastseenuid> FLAGS (NewFlags events
        //    must be manually added)
        // 4. Check for removed messages (Remove events must be manually added)
        // 5. Process generated events
        // 6. Return new envelopes

        // Step 1: Check UIDVALIDITY
        let select_response = self.select_mailbox(mailbox_hash, true).await?;
        let Some(select_response_uidvalidity) = select_response.uidvalidity else {
            // Server does not support UIDVALIDITY, so there's no point in caching.
            return Ok(None);
        };
        if Some(select_response_uidvalidity) != Some(cached_uidvalidity) {
            self.state
                .uid_store
                .init_mailbox(mailbox_hash, &select_response)?;
            return Ok(None);
        }

        self.state
            .uid_store
            .update_mailbox(mailbox_hash, &select_response)?;
        let counters = {
            let f = &self.state.uid_store.mailboxes.lock().await[&mailbox_hash];
            f.counters.clone()
        };

        let mut refresh_events = vec![];
        let mut new_envelopes = vec![];

        if self.state.forward_untagged_responses.is_none() {
            self.state.forward_untagged_responses = Some(vec![]);
        }

        // Step 2. Discover New Messages and Changes to Old Messages

        // tag1 UID FETCH <lastseenuid+1>:* <descriptors>
        let _tag = self
            .send_command(CommandBody::fetch(
                SequenceSet::from(lastseenuid.saturating_add(1)..),
                crate::imap::email::common_data_items(),
                true,
            )?)
            .await?;
        // tag2 UID FETCH 1:<lastseenuid> FLAGS
        let tag = self
            .send_command(CommandBody::Fetch {
                sequence_set: SequenceSet::from(..=lastseenuid),
                macro_or_item_names: MacroOrMessageDataItemNames::MessageDataItemNames(vec![
                    MessageDataItemName::Flags,
                ]),
                uid: true,
                modifiers: vec![],
            })
            .await?;
        self.read_response(tag)
            .await?
            .chain_err_kind(ErrorKind::None)?;
        // "1) update cached flags for old messages;"
        // This is done for us when the FETCH item is processed

        // "2) find out which old messages got expunged"
        // We need to check if any cached envs are missing from the updated msn_index:
        {
            let (cached_envs, valid_envs) = {
                let uid_index = self.state.uid_store.uid_index.lock().unwrap();
                let cached_envs = self
                    .state
                    .uid_store
                    .envelopes
                    .lock()
                    .unwrap()
                    .iter()
                    .filter_map(|(h, cenv)| {
                        if cenv.mailbox_hash == mailbox_hash {
                            Some(*h)
                        } else {
                            None
                        }
                    })
                    .collect::<BTreeSet<EnvelopeHash>>();
                let valid_envs = self
                    .state
                    .msn_index
                    .get(&mailbox_hash)
                    .map(|msn_index| {
                        msn_index
                            .values()
                            .filter_map(|uid| uid_index.get(&(mailbox_hash, *uid)).cloned())
                            .collect::<BTreeSet<EnvelopeHash>>()
                    })
                    .unwrap_or_default();
                (cached_envs, valid_envs)
            };
            let mut env_lck = self.state.uid_store.envelopes.lock().unwrap();
            let mut counters = counters.lock().unwrap();
            for env_hash in cached_envs.difference(&valid_envs) {
                refresh_events.push((
                    env_lck[env_hash].uid,
                    RefreshEvent {
                        mailbox_hash,
                        account_hash: self.state.uid_store.account_hash,
                        kind: RefreshEventKind::Remove(*env_hash),
                    },
                ));
                counters.unseen.remove(*env_hash);
                counters.total.remove(*env_hash);
                env_lck.remove(env_hash);
            }
        }

        // 3) "build a mapping between message numbers and UIDs (for old
        // messages)." this is done for us by the connection

        let mut deferred_events = vec![];
        if let Some(events) = self.state.forward_untagged_responses.take() {
            let env_lck = self.state.uid_store.envelopes.lock().unwrap();
            for event in events {
                match event {
                    RefreshEvent {
                        kind: RefreshEventKind::Create(env),
                        account_hash,
                        mailbox_hash,
                    } => {
                        if let Some(uid) = env_lck.get(&env.hash()).map(|c| c.uid) {
                            if uid > lastseenuid {
                                new_envelopes.push(*env);
                            } else {
                                refresh_events.push((
                                    uid,
                                    RefreshEvent {
                                        kind: RefreshEventKind::Create(env),
                                        account_hash,
                                        mailbox_hash,
                                    },
                                ));
                            }
                        } else {
                            deferred_events.push(RefreshEvent {
                                kind: RefreshEventKind::Create(env),
                                account_hash,
                                mailbox_hash,
                            });
                        }
                    }
                    ev @ RefreshEvent {
                        kind: RefreshEventKind::Update(env_hash, _),
                        ..
                    } => {
                        if let Some(uid) = env_lck.get(&env_hash).map(|c| c.uid) {
                            refresh_events.push((uid, ev));
                        } else {
                            deferred_events.push(ev);
                        }
                    }
                    ev @ RefreshEvent {
                        kind: RefreshEventKind::Rename(old_hash, _),
                        ..
                    } => {
                        if let Some(uid) = env_lck.get(&old_hash).map(|c| c.uid) {
                            refresh_events.push((uid, ev));
                        } else {
                            deferred_events.push(ev);
                        }
                    }
                    ev @ RefreshEvent {
                        kind: RefreshEventKind::Remove(env_hash),
                        ..
                    } => {
                        if let Some(uid) = env_lck.get(&env_hash).map(|c| c.uid) {
                            refresh_events.push((uid, ev));
                        } else {
                            deferred_events.push(ev);
                        }
                    }
                    ev @ RefreshEvent {
                        kind: RefreshEventKind::NewFlags(env_hash, _),
                        ..
                    } => {
                        if let Some(uid) = env_lck.get(&env_hash).map(|c| c.uid) {
                            refresh_events.push((uid, ev));
                        } else {
                            deferred_events.push(ev);
                        }
                    }
                    other => deferred_events.push(other),
                }
            }
        }
        self.state.uid_store.update(mailbox_hash, &refresh_events)?;
        let refresh_events = refresh_events.into_iter().map(|(_uid, ev)| ev).collect();
        for evs in [refresh_events, deferred_events] {
            if let Ok(bev) = evs.try_into() {
                self.state.add_backend_event(bev);
            }
        }
        Ok(Some(new_envelopes))
    }

    /// Resync with `CONDSTORE` Extension
    ///
    /// Re-sync IMAP state by following the strategy described in
    /// [RFC4549](https://datatracker.ietf.org/doc/rfc4549/) "Synchronization Operations for
    /// Disconnected IMAP4 Clients", Section 6.1 "CONDSTORE Extension"
    pub async fn resync_condstore(
        &mut self,
        mailbox_hash: MailboxHash,
        cached_uidvalidity: UID,
        lastseenuid: UID,
        cached_highestmodseq: ModSequence,
    ) -> Result<Option<Vec<Envelope>>> {
        // Plan:
        //
        // 1. Check UIDVALIDITY and mailbox HIGHESTMODSEQ.
        // 2. Discover New Messages and Changes to Old Messages (Section 4.3.1.) i. tag1
        //    UID FETCH <lastseenuid+1>:* <descriptors> (Create events are created from
        //    return value) ii. tag2 UID FETCH 1:<lastseenuid> FLAGS (NewFlags events
        //    must be manually added)
        // 4. Check for removed messages (Remove events must be manually added)
        // 5. Process generated events
        // 6. Return new envelopes

        // Step 1: Check UIDVALIDITY and mailbox HIGHESTMODSEQ
        // check UIDVALIDITY. If fail, discard cache and rebuild
        let select_response = self.select_mailbox(mailbox_hash, true).await?;
        let Some(select_response_uidvalidity) = select_response.uidvalidity else {
            // Server does not support UIDVALIDITY, so there's no point in caching.
            return Ok(None);
        };
        if Some(select_response_uidvalidity) != Some(cached_uidvalidity) {
            self.state
                .uid_store
                .init_mailbox(mailbox_hash, &select_response)?;
            return Ok(None);
        }

        self.state
            .uid_store
            .update_mailbox(mailbox_hash, &select_response)?;

        let new_highestmodseq = match select_response.highestmodseq {
            None => {
                return self
                    .resync_basic(mailbox_hash, cached_uidvalidity, lastseenuid)
                    .await
            }
            Some(Err(_)) => {
                self.state
                    .uid_store
                    .highestmodseqs
                    .lock()
                    .unwrap()
                    .insert(mailbox_hash, Err(()));
                return self
                    .resync_basic(mailbox_hash, cached_uidvalidity, lastseenuid)
                    .await;
            }
            Some(Ok(v)) => v,
        };

        let counters = {
            let f = &self.state.uid_store.mailboxes.lock().await[&mailbox_hash];
            f.counters.clone()
        };

        if self.state.forward_untagged_responses.is_none() {
            self.state.forward_untagged_responses = Some(vec![]);
        }

        let mut refresh_events = vec![];
        let mut new_envelopes = vec![];

        // 1b) Check the mailbox HIGHESTMODSEQ.
        // If the cached value is the same as the one returned by the server, skip
        // fetching message flags on step 2-II, i.e., the client only has to
        // find out which messages got expunged.
        if cached_highestmodseq != new_highestmodseq {
            //   I)  Discover new messages.

            //   II) Discover changes to old messages and flags for new messages
            //       using
            //       "FETCH 1:* (FLAGS) (CHANGEDSINCE <cached-value>)" or
            //       "SEARCH MODSEQ <cached-value>".

            // 2. tag1 UID FETCH <lastseenuid+1>:* <descriptors>
            let _tag = self
                .send_command(CommandBody::Fetch {
                    sequence_set: (lastseenuid.saturating_add(1)..).into(),
                    macro_or_item_names: crate::imap::email::common_data_items(),
                    uid: true,
                    modifiers: vec![],
                })
                .await?;

            // 3. tag2 UID FETCH 1:<lastseenuid> FLAGS

            let sequence_set = if lastseenuid.get() < 2 {
                (ONE..).into()
            } else {
                (ONE..lastseenuid).try_into()?
            };
            let tag = self
                .send_command(CommandBody::Fetch {
                    sequence_set,
                    macro_or_item_names: MacroOrMessageDataItemNames::MessageDataItemNames(vec![
                        MessageDataItemName::Uid,
                        MessageDataItemName::Flags,
                    ]),
                    uid: true,
                    modifiers: vec![FetchModifier::ChangedSince(cached_highestmodseq.into())],
                })
                .await?;
            self.read_response(tag)
                .await?
                .chain_err_kind(ErrorKind::None)?;
            self.state
                .uid_store
                .highestmodseqs
                .lock()
                .unwrap()
                .insert(mailbox_hash, Ok(new_highestmodseq));
        }
        {
            let (cached_envs, valid_envs) = {
                let uid_index = self.state.uid_store.uid_index.lock().unwrap();
                let cached_envs = self
                    .state
                    .uid_store
                    .envelopes
                    .lock()
                    .unwrap()
                    .iter()
                    .filter_map(|(h, cenv)| {
                        if cenv.mailbox_hash == mailbox_hash {
                            Some(*h)
                        } else {
                            None
                        }
                    })
                    .collect::<BTreeSet<EnvelopeHash>>();
                let valid_envs = self
                    .state
                    .msn_index
                    .get(&mailbox_hash)
                    .map(|msn_index| {
                        msn_index
                            .values()
                            .filter_map(|uid| uid_index.get(&(mailbox_hash, *uid)).cloned())
                            .collect::<BTreeSet<EnvelopeHash>>()
                    })
                    .unwrap_or_default();
                (cached_envs, valid_envs)
            };
            let mut env_lck = self.state.uid_store.envelopes.lock().unwrap();
            let mut counters = counters.lock().unwrap();
            for env_hash in cached_envs.difference(&valid_envs) {
                refresh_events.push((
                    env_lck[env_hash].uid,
                    RefreshEvent {
                        mailbox_hash,
                        account_hash: self.state.uid_store.account_hash,
                        kind: RefreshEventKind::Remove(*env_hash),
                    },
                ));
                counters.unseen.remove(*env_hash);
                counters.total.remove(*env_hash);
                env_lck.remove(env_hash);
            }
        }

        let mut deferred_events = vec![];
        if let Some(events) = self.state.forward_untagged_responses.take() {
            let env_lck = self.state.uid_store.envelopes.lock().unwrap();
            for event in events {
                match event {
                    RefreshEvent {
                        kind: RefreshEventKind::Create(env),
                        account_hash,
                        mailbox_hash,
                    } => {
                        if let Some(uid) = env_lck.get(&env.hash()).map(|c| c.uid) {
                            if uid > lastseenuid {
                                new_envelopes.push(*env);
                            } else {
                                refresh_events.push((
                                    uid,
                                    RefreshEvent {
                                        kind: RefreshEventKind::Create(env),
                                        account_hash,
                                        mailbox_hash,
                                    },
                                ));
                            }
                        } else {
                            deferred_events.push(RefreshEvent {
                                kind: RefreshEventKind::Create(env),
                                account_hash,
                                mailbox_hash,
                            });
                        }
                    }
                    ev @ RefreshEvent {
                        kind: RefreshEventKind::Update(env_hash, _),
                        ..
                    } => {
                        if let Some(uid) = env_lck.get(&env_hash).map(|c| c.uid) {
                            refresh_events.push((uid, ev));
                        } else {
                            deferred_events.push(ev);
                        }
                    }
                    ev @ RefreshEvent {
                        kind: RefreshEventKind::Rename(old_hash, _),
                        ..
                    } => {
                        if let Some(uid) = env_lck.get(&old_hash).map(|c| c.uid) {
                            refresh_events.push((uid, ev));
                        } else {
                            deferred_events.push(ev);
                        }
                    }
                    ev @ RefreshEvent {
                        kind: RefreshEventKind::Remove(env_hash),
                        ..
                    } => {
                        if let Some(uid) = env_lck.get(&env_hash).map(|c| c.uid) {
                            refresh_events.push((uid, ev));
                        } else {
                            deferred_events.push(ev);
                        }
                    }
                    ev @ RefreshEvent {
                        kind: RefreshEventKind::NewFlags(env_hash, _),
                        ..
                    } => {
                        if let Some(uid) = env_lck.get(&env_hash).map(|c| c.uid) {
                            refresh_events.push((uid, ev));
                        } else {
                            deferred_events.push(ev);
                        }
                    }
                    other => deferred_events.push(other),
                }
            }
        }
        self.state.uid_store.update(mailbox_hash, &refresh_events)?;
        let refresh_events = refresh_events.into_iter().map(|(_uid, ev)| ev).collect();
        for evs in [refresh_events, deferred_events] {
            if let Ok(bev) = evs.try_into() {
                self.state.add_backend_event(bev);
            }
        }
        Ok(Some(new_envelopes))
    }

    pub async fn init_mailbox(&mut self, mailbox_hash: MailboxHash) -> Result<SelectResponse> {
        if self
            .state
            .msn_index
            .get(&mailbox_hash)
            .map(|i| i.is_empty())
            .unwrap_or(true)
        {
            _ = self.create_uid_msn_cache(mailbox_hash).await?;
        }
        // first SELECT the mailbox to discover READ/WRITE permissions (because EXAMINE only always
        // returns READ-ONLY)
        let select_response = self.select_mailbox(mailbox_hash, true).await?;
        // Reselecting the same mailbox with EXAMINE prevents expunging
        self.examine_mailbox(mailbox_hash, true).await?;
        Ok(select_response)
    }
}
