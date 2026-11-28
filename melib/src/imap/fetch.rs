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

use std::{collections::HashSet, sync::Arc};

use imap_codec::imap_types::{
    command::CommandBody,
    sequence::{SequenceSet, ONE},
};

use crate::{
    backends::{MailboxHash, RefreshEventKind},
    email::{Envelope, EnvelopeHash},
    error::{ErrorKind, Result, ResultIntoError as _},
    imap::{
        connection::ConnectionMutex, email::generate_envelope_hash, sync::cache::CachedState,
        ImapCache as _, ImapConnection, SelectResponse, UIDStore, UID,
    },
};

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum FetchStage {
    #[default]
    InitialFresh,
    InitialCache,
    FromCache {
        max_uid: UID,
        batch: usize,
        cached_state: CachedState,
    },
    ResyncCache,
    FreshFetch {
        max_uid: UID,
    },
    Finished,
}

#[derive(Debug)]
pub struct FetchState {
    pub stage: FetchStage,
    pub connection: Arc<ConnectionMutex>,
    pub mailbox_hash: MailboxHash,
    pub uid_store: Arc<UIDStore>,
    pub batch_size: UID,
    pub cache_batch_size: UID,
}

impl FetchState {
    pub async fn chunk(&mut self) -> Result<Vec<Envelope>> {
        loop {
            match self.stage {
                FetchStage::InitialFresh => {
                    let select_response = self
                        .connection
                        .lock()
                        .await?
                        .init_mailbox(self.mailbox_hash)
                        .await?;
                    _ = self
                        .uid_store
                        .update_mailbox(self.mailbox_hash, &select_response);

                    if select_response.exists == 0 {
                        self.stage = FetchStage::Finished;
                        return Ok(Vec::new());
                    }
                    self.stage = FetchStage::FreshFetch {
                        max_uid: select_response.uidnext.unwrap_or(UID::MAX),
                    };
                    continue;
                }
                FetchStage::InitialCache => {
                    let mailbox_hash = self.mailbox_hash;
                    let Some(cached_state) = self
                        .uid_store
                        .cached_states
                        .lock()
                        .unwrap()
                        .remove(&mailbox_hash)
                    else {
                        self.stage = FetchStage::InitialFresh;
                        continue;
                    };
                    let select_response = self
                        .connection
                        .lock()
                        .await?
                        .select_mailbox(self.mailbox_hash, false)
                        .await?;
                    if let Err(err) = self
                        .uid_store
                        .update_mailbox(self.mailbox_hash, &select_response)
                        .chain_err_summary(|| {
                            format!("Could not update cache for mailbox {}.", self.mailbox_hash)
                        })
                    {
                        (self.uid_store.event_consumer)(self.uid_store.account_hash, err.into());
                    }
                    if select_response.uidvalidity != Some(cached_state.cached_uidvalidity) {
                        self.stage = FetchStage::InitialFresh;
                        continue;
                    }
                    self.stage = FetchStage::FromCache {
                        max_uid: cached_state.lastseenuid,
                        batch: 0,
                        cached_state,
                    };
                    continue;
                }
                FetchStage::FromCache {
                    max_uid,
                    batch,
                    cached_state,
                } => {
                    let cache_batch_size = if batch == 0 {
                        UID::new(500).unwrap()
                    } else {
                        self.cache_batch_size
                    };
                    let res = self.cached_envs(max_uid, cache_batch_size).await;
                    match res {
                        Ok(Some(mut cached_payload)) => {
                            self.stage = match UID::new(
                                max_uid.get().saturating_sub(cache_batch_size.get()),
                            ) {
                                None => FetchStage::Finished,
                                Some(new_max_uid) => FetchStage::FromCache {
                                    max_uid: new_max_uid,
                                    batch: batch + 1,
                                    cached_state,
                                },
                            };
                            let counters = {
                                let f = &self.uid_store.mailboxes.lock().await[&self.mailbox_hash];
                                f.counters.clone()
                            };
                            {
                                let mut counters = counters.lock().unwrap();
                                counters.unseen.insert_existing_set(
                                    cached_payload
                                        .iter()
                                        .filter_map(|env| {
                                            if !env.is_seen() {
                                                Some(env.hash())
                                            } else {
                                                None
                                            }
                                        })
                                        .collect(),
                                );
                                counters.total.insert_existing_set(
                                    cached_payload.iter().map(|env| env.hash()).collect::<_>(),
                                );
                            }
                            if self.stage == FetchStage::Finished {
                                let mut conn = self.connection.lock().await?;
                                let mailbox_hash = self.mailbox_hash;
                                let res = conn.resync(mailbox_hash, cached_state).await;
                                if let Ok(Some(payload)) = res {
                                    let mut counters = counters.lock().unwrap();
                                    counters.unseen.insert_existing_set(
                                        payload
                                            .iter()
                                            .filter_map(|env| {
                                                if !env.is_seen() {
                                                    Some(env.hash())
                                                } else {
                                                    None
                                                }
                                            })
                                            .collect(),
                                    );
                                    counters.total.insert_existing_set(
                                        payload.iter().map(|env| env.hash()).collect::<_>(),
                                    );
                                    cached_payload.extend(payload);
                                }
                            }
                            return Ok(cached_payload);
                        }
                        Err(err) => {
                            imap_log!(
                                error,
                                self.connection.lock().await?,
                                "IMAP cache error: could not fetch cache for {}. Reason: {}",
                                self.uid_store.account_name,
                                err
                            );
                            // Try resetting the database
                            if let Err(err) = self.uid_store.reset() {
                                imap_log!(
                                    error,
                                    self.connection.lock().await?,
                                    "IMAP cache error: could not reset cache for {}. Reason: {}",
                                    self.uid_store.account_name,
                                    err
                                );
                            }
                            self.stage = FetchStage::InitialFresh;
                            continue;
                        }
                        Ok(None) => {
                            self.stage = FetchStage::InitialFresh;
                            continue;
                        }
                    }
                }
                FetchStage::ResyncCache => {
                    let mut conn = self.connection.lock().await?;
                    let select_response = conn.init_mailbox(self.mailbox_hash).await?;
                    match self
                        .uid_store
                        .update_mailbox(self.mailbox_hash, &select_response)
                    {
                        Err(err) if err.kind.is_not_found() => {
                            _ = self
                                .uid_store
                                .init_mailbox(self.mailbox_hash, &select_response);
                        }
                        Err(err) => {
                            (self.uid_store.event_consumer)(
                                self.uid_store.account_hash,
                                err.set_summary(format!(
                                    "Could not update cache for mailbox {}.",
                                    self.mailbox_hash
                                ))
                                .into(),
                            );
                        }
                        Ok(()) => {
                            self.stage = FetchStage::InitialCache;
                            continue;
                        }
                    }
                    self.stage = FetchStage::InitialFresh;
                    continue;
                }
                FetchStage::FreshFetch { max_uid } => {
                    let Self {
                        ref mut stage,
                        ref connection,
                        mailbox_hash,
                        ref mut uid_store,
                        batch_size,
                        cache_batch_size: _,
                    } = self;
                    let mailbox_hash = *mailbox_hash;
                    let (mailbox_path, counters, no_select) = {
                        let f = &uid_store.mailboxes.lock().await[&mailbox_hash];
                        (f.imap_path().to_string(), f.counters.clone(), f.no_select)
                    };
                    if no_select {
                        self.stage = FetchStage::Finished;
                        return Ok(Vec::new());
                    }
                    let mut conn = connection.lock().await?;
                    let mut max_uid_left = max_uid;

                    let mut envelopes = Vec::with_capacity(batch_size.get() as usize);
                    conn.examine_mailbox(mailbox_hash, false).await?;
                    let (sequence_set, iter_max) = if max_uid_left == ONE {
                        (SequenceSet::from(ONE), ONE)
                    } else {
                        let min = UID::new(max_uid_left.get().saturating_sub(batch_size.get()))
                            .unwrap_or(ONE);
                        let max = max_uid_left;
                        max_uid_left = min;

                        (SequenceSet::from(min..=max), max)
                    };
                    if conn.state.forward_untagged_responses.is_none() {
                        conn.state.forward_untagged_responses = Some(vec![]);
                    }
                    let tag = conn
                        .send_command(CommandBody::Fetch {
                            sequence_set: sequence_set.clone(),
                            macro_or_item_names: crate::imap::email::common_data_items(),
                            uid: true,
                            modifiers: vec![],
                        })
                        .await?;
                    conn.read_response(tag)
                        .await?
                        .chain_err_kind(ErrorKind::None)?;
                    {
                        let data_items_lck = uid_store.data_items.lock().unwrap();

                        for uid in sequence_set.iter(iter_max) {
                            use imap_types::fetch::MessageDataItem;

                            let Some(data_items) = data_items_lck.get(&(mailbox_hash, uid)) else {
                                continue;
                            };
                            let Some(MessageDataItem::Envelope(env_item)) = data_items
                                .iter()
                                .find(|i| matches!(i, MessageDataItem::Envelope(_)))
                            else {
                                continue;
                            };
                            let mut env: Envelope = <Envelope as From<_>>::from(env_item);
                            env.set_hash(generate_envelope_hash(&mailbox_path, &uid));
                            if let Some(flags) = data_items.iter().find_map(|i| {
                                if let MessageDataItem::Flags(f) = i {
                                    Some(f)
                                } else {
                                    None
                                }
                            }) {
                                env.set_flags_from_fetch(flags, uid_store);
                            }
                            if let Some(bodystructure) = data_items.iter().find_map(|i| {
                                if let MessageDataItem::BodyStructure(b) = i {
                                    Some(b)
                                } else {
                                    None
                                }
                            }) {
                                env.set_has_attachments_from_fetch(bodystructure);
                            }
                            while let Some(MessageDataItem::BodyExt {
                                section:
                                    Some(imap_types::fetch::Section::HeaderFields(None, field_names)),
                                origin: None,
                                data,
                            }) = data_items
                                .iter()
                                .find(|i| matches!(i, MessageDataItem::BodyExt { .. }))
                            {
                                if env.set_references_from_fetch(field_names.as_ref(), data) {
                                    break;
                                }
                            }
                            uid_store
                                .hash_index
                                .lock()
                                .unwrap()
                                .insert(env.hash(), (uid, mailbox_hash));
                            uid_store
                                .uid_index
                                .lock()
                                .unwrap()
                                .insert((mailbox_hash, uid), env.hash());
                            envelopes.push(env);
                        }

                        drop(data_items_lck);
                    }
                    let mut env_hashes = envelopes
                        .iter()
                        .map(|env| env.hash())
                        .collect::<HashSet<_>>();
                    let mut bevs = vec![];
                    for ev in conn
                        .state
                        .forward_untagged_responses
                        .take()
                        .unwrap_or_default()
                    {
                        match ev.kind {
                            RefreshEventKind::Create(env) => {
                                if env_hashes.insert(env.hash()) {
                                    envelopes.push(*env);
                                }
                            }
                            _ => bevs.push(ev),
                        }
                    }
                    if let Ok(bev) = bevs.try_into() {
                        conn.state.add_backend_event(bev);
                    }

                    drop(conn);
                    if max_uid_left == ONE {
                        let mut counters = counters.lock().unwrap();
                        counters.unseen.set_not_yet_seen(0);
                        counters.total.set_not_yet_seen(0);
                        *stage = FetchStage::Finished;
                    } else {
                        *stage = FetchStage::FreshFetch {
                            max_uid: max_uid_left,
                        };
                    }
                    return Ok(envelopes);
                }
                FetchStage::Finished => {
                    return Ok(vec![]);
                }
            }
        }
    }

    fn load_cache(
        conn: &ImapConnection,
        mailbox_hash: MailboxHash,
        max_uid: UID,
        batch_size: UID,
        select_response: SelectResponse,
    ) -> Option<Result<Vec<EnvelopeHash>>> {
        let mut uid_store = conn.state.uid_store.clone();
        if let Err(err) = uid_store
            .update_mailbox(mailbox_hash, &select_response)
            .chain_err_summary(|| format!("Could not load cache for mailbox {mailbox_hash}."))
        {
            (uid_store.event_consumer)(uid_store.account_hash, err.into());
        }
        match uid_store.mailbox_state(mailbox_hash) {
            Err(err) => return Some(Err(err)),
            Ok(Some(_)) => {}
            Ok(None) => {
                return None;
            }
        };
        match uid_store.envelopes(mailbox_hash, max_uid, batch_size) {
            Ok(Some(envs)) => Some(Ok(envs)),
            Ok(None) => None,
            Err(err) => Some(Err(err)),
        }
    }

    async fn cached_envs(
        &mut self,
        max_uid: UID,
        batch_size: UID,
    ) -> Result<Option<Vec<Envelope>>> {
        let Self {
            stage: _,
            ref mut connection,
            mailbox_hash,
            ref uid_store,
            batch_size: _,
            cache_batch_size: _,
        } = self;
        let mailbox_hash = *mailbox_hash;
        if !uid_store.keep_offline_cache() {
            return Ok(None);
        }
        {
            let mut conn = connection.lock().await?;
            let select_response = conn.select_mailbox(mailbox_hash, false).await?;
            match Self::load_cache(&conn, mailbox_hash, max_uid, batch_size, select_response) {
                None => Ok(None),
                Some(Ok(env_hashes)) => {
                    let env_lck = uid_store.envelopes.lock().unwrap();
                    Ok(Some(
                        env_hashes
                            .into_iter()
                            .filter_map(|env_hash| {
                                env_lck.get(&env_hash).map(|c_env| c_env.inner.clone())
                            })
                            .collect::<Vec<Envelope>>(),
                    ))
                }
                Some(Err(err)) => Err(err),
            }
        }
    }
}
