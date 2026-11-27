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

use imap_codec::imap_types::{command::CommandBody, search::SearchKey, sequence::SequenceSet};

use crate::{
    backends::{BackendEvent, BackendMailbox as _, RefreshEvent, RefreshEventKind::*, TagHash},
    error::*,
    imap::{
        email::common_attributes,
        protocol_parser::{
            generate_envelope_hash, FetchResponse, ImapLineSplit as _, RequiredResponses,
            UntaggedResponse,
        },
        sync::cache::ImapCache as _,
        ImapConnection, MailboxSelection, UID,
    },
};

impl ImapConnection {
    pub async fn process_untagged(
        &mut self,
        untagged_response: UntaggedResponse<'_>,
    ) -> Result<Option<BackendEvent>> {
        macro_rules! try_fail {
            ($mailbox_hash: expr, $($result:expr $(,)*)+) => {
                $(if let Err(err) = $result {
                    self.state.uid_store.is_online.lock().unwrap().1 = Err(err.clone());
                    imap_log!(trace, self, "failure: {}", err.to_string());
                    log::debug!("failure: {}", err.to_string());
                    Err(err)
                } else { Ok(()) }?;)+
            };
        }
        let mailbox_hash = match self.stream.as_ref()?.current_mailbox {
            MailboxSelection::Select {
                mailbox_hash: h, ..
            }
            | MailboxSelection::Examine {
                mailbox_hash: h, ..
            } => h,
            MailboxSelection::None => return Ok(None),
        };
        let mailbox =
            std::clone::Clone::clone(&self.state.uid_store.mailboxes.lock().await[&mailbox_hash]);

        let mut response = Vec::with_capacity(8 * 1024);
        match untagged_response {
            UntaggedResponse::Bye { reason } => {
                self.state.uid_store.is_online.lock().unwrap().1 = Err(reason.into());
                Err(reason.into())
            }
            UntaggedResponse::Expunge(n) => {
                let Some(deleted_uid) = self
                    .state
                    .msn_index
                    .get_mut(&mailbox_hash)
                    .and_then(|msn_index| msn_index.expunge(&n))
                else {
                    log::debug!(
                        "Received expunge {} but mailbox msn index is {:?}",
                        n,
                        self.state.msn_index.get(&mailbox_hash)
                    );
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
                            "Could not update cache for mailbox_hash = {:?} uid, events = {:?}: \
                             err = {}",
                            mailbox_hash,
                            uid_events,
                            err
                        );
                    }
                    return Ok(uid_events
                        .into_iter()
                        .map(|(_, ev)| ev)
                        .collect::<Vec<_>>()
                        .try_into()
                        .ok());
                };
                imap_log!(trace, self, "expunge {}, UID = {}", n, deleted_uid);
                let Some(deleted_hash) = self
                    .state
                    .uid_store
                    .uid_index
                    .lock()
                    .unwrap()
                    .remove(&(mailbox_hash, deleted_uid))
                else {
                    return Ok(None);
                };
                {
                    let mut mboxes = self.state.uid_store.mailboxes.lock().await;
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
                let pair = [(
                    deleted_uid,
                    RefreshEvent {
                        account_hash: self.state.uid_store.account_hash,
                        mailbox_hash,
                        kind: Remove(deleted_hash),
                    },
                )];

                if let Err(err) = self
                    .state
                    .uid_store
                    .update(mailbox_hash, &pair)
                    .or_else(ignore_not_found)
                {
                    log::error!(
                        "Could not update cache for mailbox_hash = {:?} uid = {:?}, events = \
                         {:?}: err = {}",
                        mailbox_hash,
                        deleted_uid,
                        pair,
                        err
                    );
                }
                let [(_, event)] = pair;
                Ok(Some(event.into()))
            }
            UntaggedResponse::Exists(n) => {
                // > The EXISTS response reports the number of messages in the mailbox.
                // > This response occurs as a result of a SELECT or EXAMINE command and
                // > if the size of the mailbox changes (e.g., new messages).
                // > The update from the EXISTS response MUST be remembered by the client.
                // rfc9051 7.4.1. EXISTS Response
                let mut events = vec![];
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
                    n,
                    previous_exists
                );
                let mut fetch_responses = if previous_exists.map(|v| v.get() > n).unwrap_or(false) {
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
                            "Could not update cache for mailbox_hash = {:?} uid, events = {:?}: \
                             err = {}",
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
                    let (required_responses, macro_or_item_names) =
                        crate::imap::email::common_attributes();
                    self.send_command(CommandBody::Fetch {
                        sequence_set,
                        macro_or_item_names,
                        uid: true,
                        modifiers: vec![],
                    })
                    .await?;
                    self.read_response(&mut response, required_responses)
                        .await?;
                    match super::protocol_parser::fetch_responses(&response) {
                        Ok((_, mut v, _)) => {
                            // Remove lastseenuid
                            v.retain(|fr| fr.uid != lastseenuid);
                            v
                        }
                        Err(err) => {
                            imap_log!(
                                trace,
                                self,
                                "Error when parsing FETCH response after untagged exists {:?}",
                                err
                            );
                            return Ok(None);
                        }
                    }
                } else if (previous_exists, n) == (None, 0) {
                    // Nothing to do.
                    return Ok(None);
                } else {
                    let previous_exists = previous_exists.map(|p| p.get()).unwrap_or(0);
                    let sequence_set = if previous_exists == n || (previous_exists + 1) == n {
                        n.try_into()?
                    } else {
                        SequenceSet::try_from((previous_exists + 1)..=n)?
                    };
                    let (required_responses, attributes) = common_attributes();
                    try_fail!(
                        mailbox_hash,
                        self.send_command(CommandBody::fetch(sequence_set, attributes, false)?).await
                        self.read_response(&mut response, required_responses).await
                    );
                    match super::protocol_parser::fetch_responses(&response) {
                        Ok((_, v, _)) => v,
                        Err(err) => {
                            imap_log!(
                                trace,
                                self,
                                "Error when parsing FETCH response after untagged exists {:?}",
                                err
                            );
                            return Ok(None);
                        }
                    }
                };
                imap_log!(trace, self, "responses len is {}", fetch_responses.len());
                let mut recreate_msn = false;
                for FetchResponse {
                    ref uid,
                    ref mut envelope,
                    ref mut flags,
                    ref references,
                    ref message_sequence_number,
                    ..
                } in &mut fetch_responses
                {
                    if uid.is_none() || flags.is_none() || envelope.is_none() {
                        continue;
                    }
                    let uid = uid.unwrap();
                    let env = envelope.as_mut().unwrap();
                    env.set_hash(generate_envelope_hash(mailbox.imap_path(), &uid));
                    if let Some(value) = references {
                        env.set_references(value);
                    }
                    {
                        let mut tag_lck =
                            self.state.uid_store.collection.tag_index.write().unwrap();
                        let mut counters = mailbox.counters.lock().unwrap();
                        if let Some((flags, keywords)) = flags {
                            env.set_flags(*flags);
                            if !env.is_seen() {
                                counters.unseen.insert_new(env.hash());
                            }
                            for f in keywords {
                                let hash = TagHash::from_bytes(f.as_bytes());
                                tag_lck.entry(hash).or_insert_with(|| f.to_string());
                                env.tags_mut().insert(hash);
                            }
                        }
                        counters.total.insert_new(env.hash());
                    }
                    recreate_msn |= !self
                        .state
                        .msn_index
                        .entry(mailbox_hash)
                        .or_default()
                        .insert(*message_sequence_number, uid);
                    self.state
                        .uid_store
                        .hash_index
                        .lock()
                        .unwrap()
                        .insert(env.hash(), (uid, mailbox_hash));
                    self.state
                        .uid_store
                        .uid_index
                        .lock()
                        .unwrap()
                        .insert((mailbox_hash, uid), env.hash());
                }
                if recreate_msn {
                    self.create_uid_msn_cache(mailbox_hash).await?;
                }
                {
                    if let Err(err) = self
                        .state
                        .uid_store
                        .insert_envelopes(mailbox_hash, &fetch_responses)
                        .or_else(ignore_not_found)
                        .chain_err_summary(|| {
                            format!(
                                "Could not save envelopes in cache for mailbox {}",
                                mailbox.imap_path()
                            )
                        })
                    {
                        imap_log!(info, self, "{}", err);
                    }
                }
                for response in fetch_responses {
                    if let FetchResponse {
                        envelope: Some(envelope),
                        ..
                    } = response
                    {
                        imap_log!(
                            trace,
                            self,
                            "Create event {} {} {}",
                            envelope.hash(),
                            envelope.subject(),
                            mailbox.path(),
                        );
                        events.push(RefreshEvent {
                            account_hash: self.state.uid_store.account_hash,
                            mailbox_hash,
                            kind: Create(Box::new(envelope)),
                        });
                    }
                }
                Ok(events.try_into().ok())
            }
            UntaggedResponse::Recent(_) => {
                try_fail!(
                    mailbox_hash,
                    self.send_command(CommandBody::search(None, SearchKey::Recent.into(), true)).await
                    self.read_response(&mut response, RequiredResponses::SEARCH).await
                );
                match super::protocol_parser::search_results(&response)
                    .map(|(_, v)| v)
                    .map_err(Error::from)
                {
                    Ok(v) if v.is_empty() => {
                        imap_log!(trace, self, "UID SEARCH RECENT returned no results");
                        Ok(None)
                    }
                    Ok(v) => {
                        let (required_responses, attributes) = common_attributes();
                        try_fail!(
                            mailbox_hash,
                            self.send_command(CommandBody::fetch(v.as_slice(), attributes, true)?).await
                            self.read_response(&mut response, required_responses).await
                        );
                        let mut v = match super::protocol_parser::fetch_responses(&response) {
                            Ok((_, v, _)) => v,
                            Err(err) => {
                                imap_log!(
                                    debug,
                                    self,
                                    "Error when parsing FETCH response after untagged recent {:?}",
                                    err
                                );
                                return Ok(None);
                            }
                        };
                        imap_log!(trace, self, "responses len is {}", v.len());
                        for FetchResponse {
                            ref uid,
                            ref mut envelope,
                            ref mut flags,
                            ref references,
                            ..
                        } in &mut v
                        {
                            if uid.is_none() || flags.is_none() || envelope.is_none() {
                                continue;
                            }
                            let uid = uid.unwrap();
                            let env = envelope.as_mut().unwrap();
                            env.set_hash(generate_envelope_hash(mailbox.imap_path(), &uid));
                            if let Some(value) = references {
                                env.set_references(value);
                            }
                            let mut tag_lck =
                                self.state.uid_store.collection.tag_index.write().unwrap();
                            let mut counters = mailbox.counters.lock().unwrap();
                            if let Some((flags, keywords)) = flags {
                                env.set_flags(*flags);
                                if !env.is_seen() {
                                    counters.unseen.insert_new(env.hash());
                                }
                                for f in keywords {
                                    let hash = TagHash::from_bytes(f.as_bytes());
                                    tag_lck.entry(hash).or_insert_with(|| f.to_string());
                                    env.tags_mut().insert(hash);
                                }
                            }
                            counters.total.insert_new(env.hash());
                        }
                        {
                            if let Err(err) = self
                                .state
                                .uid_store
                                .insert_envelopes(mailbox_hash, &v)
                                .or_else(ignore_not_found)
                                .chain_err_summary(|| {
                                    format!(
                                        "Could not save envelopes in cache for mailbox {}",
                                        mailbox.imap_path()
                                    )
                                })
                            {
                                log::info!("{err}");
                            }
                        }
                        let mut recreate_msn = false;
                        let mut events = vec![];
                        for response in v {
                            if let FetchResponse {
                                envelope: Some(envelope),
                                uid: Some(uid),
                                message_sequence_number,
                                ..
                            } = response
                            {
                                recreate_msn |= !self
                                    .state
                                    .msn_index
                                    .entry(mailbox_hash)
                                    .or_default()
                                    .insert(message_sequence_number, uid);
                                self.state
                                    .uid_store
                                    .hash_index
                                    .lock()
                                    .unwrap()
                                    .insert(envelope.hash(), (uid, mailbox_hash));
                                self.state
                                    .uid_store
                                    .uid_index
                                    .lock()
                                    .unwrap()
                                    .insert((mailbox_hash, uid), envelope.hash());
                                log::debug!(
                                    "Create event {} {} {}",
                                    envelope.hash(),
                                    envelope.subject(),
                                    mailbox.path(),
                                );
                                events.push(RefreshEvent {
                                    account_hash: self.state.uid_store.account_hash,
                                    mailbox_hash,
                                    kind: Create(Box::new(envelope)),
                                });
                            }
                        }
                        if recreate_msn {
                            self.create_uid_msn_cache(mailbox_hash).await?;
                        }
                        Ok(events.try_into().ok())
                    }
                    Err(err) => {
                        log::debug!(
                            "UID SEARCH RECENT err: {err}\nresp: {}",
                            String::from_utf8_lossy(&response)
                        );
                        Ok(None)
                    }
                }
            }
            UntaggedResponse::Fetch(fetch) => {
                let FetchResponse {
                    uid,
                    message_sequence_number,
                    modseq,
                    flags,
                    body: _,
                    references: _,
                    envelope: _,
                    bodystructure: _,
                    raw_fetch_value: _,
                } = *fetch;
                if let Some(flags) = flags {
                    let uid = if let Some(uid) = uid {
                        uid
                    } else {
                        try_fail!(
                            mailbox_hash,
                            self.send_command(CommandBody::search(
                                None,
                                SearchKey::SequenceSet(SequenceSet::from(message_sequence_number))
                                    .into(),
                                true
                            ))
                            .await,
                            self.read_response(&mut response, RequiredResponses::SEARCH)
                                .await,
                        );
                        match super::protocol_parser::search_results(
                            response.split_rn().next().unwrap_or(b""),
                        )
                        .map(|(_, v)| v)
                        {
                            Ok(mut v) if v.len() == 1 => v.pop().unwrap(),
                            Ok(_) => {
                                return Ok(None);
                            }
                            Err(err) => {
                                log::debug!(
                                    "SEARCH error failed: {err}. Response: {}",
                                    String::from_utf8_lossy(&response)
                                );
                                return Ok(None);
                            }
                        }
                    };
                    let recreate_msn = !self
                        .state
                        .msn_index
                        .entry(mailbox_hash)
                        .or_default()
                        .insert(message_sequence_number, uid);
                    if recreate_msn {
                        self.create_uid_msn_cache(mailbox_hash).await?;
                    }
                    log::debug!("fetch uid {} {:?}", uid, flags);
                    if let Some(env_hash) = {
                        let temp = self
                            .state
                            .uid_store
                            .uid_index
                            .lock()
                            .unwrap()
                            .get(&(mailbox_hash, uid))
                            .copied();
                        temp
                    } {
                        if !flags.0.intersects(crate::email::Flag::SEEN) {
                            for mbx in self.state.uid_store.mailboxes.lock().await.values_mut() {
                                let mut counters = mbx.counters.lock().unwrap();
                                if counters.total.contains(&env_hash) {
                                    counters.unseen.insert_new(env_hash);
                                }
                            }
                        } else {
                            for mbx in self.state.uid_store.mailboxes.lock().await.values_mut() {
                                mbx.counters.lock().unwrap().unseen.remove(env_hash);
                            }
                        }
                        mailbox.counters.lock().unwrap().total.insert_new(env_hash);
                        if let Some(modseq) = modseq {
                            self.state
                                .uid_store
                                .modseq
                                .lock()
                                .unwrap()
                                .insert(env_hash, modseq);
                        }
                        let event: [(UID, RefreshEvent); 1] = [(
                            uid,
                            RefreshEvent {
                                account_hash: self.state.uid_store.account_hash,
                                mailbox_hash,
                                kind: NewFlags(env_hash, flags),
                            },
                        )];
                        {
                            self.state.uid_store.update(mailbox_hash, &event)?;
                        }
                        let [(_, ev)] = event;
                        Ok(Some(ev.into()))
                    } else {
                        Ok(None)
                    }
                } else {
                    Ok(None)
                }
            }
        }
    }
}
