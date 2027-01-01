/*
 * meli - imap module.
 *
 * Copyright 2019 Manos Pitsidianakis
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

//! Watching for server updates with an IMAP connection using [`ImapWatchKit`].
//!
//! [`ImapWatchKit`] can asynchronously watch for IMAP server-sent updates using either
//! `IDLE` or by polling with `EXAMINE`.
//!
//! In both cases, the updates are provided with a [`futures::stream::Stream`] implementation
//! returned by either [`ImapWatchKit::idle`] or [`ImapWatchKit::poll_with_examine`].

use std::{
    collections::HashMap,
    num::NonZeroU32,
    sync::Arc,
    time::{Duration, Instant},
};

use imap_codec::imap_types::{
    command::CommandBody, core::Atom, response::Capability, search::SearchKey,
    sequence::SequenceSet,
};

use crate::{
    backends::prelude::*,
    error::{Error, ErrorKind, Result},
    imap::{
        email::common_data_items,
        sync::cache::{CachedState, ImapCache as _},
        ConnectionMutex, ImapBlockingConnection, ImapConnection, ImapLineSplit as _, ImapMailbox,
        ImapTodo, UIDStore,
    },
    utils::futures::timeout,
};

/// IMAP update watching type (See [`ImapWatchKit::idle`] and
/// [`ImapWatchKit::poll_with_examine`])
pub struct ImapWatchKit {
    /// The connection used for watching updates.
    pub conn: ImapConnection,
    /// A copy of the main connection mutex (which includes pool connections).
    pub main_conn: Arc<ConnectionMutex>,
    /// A copy of the [`UIDStore`].
    pub uid_store: Arc<UIDStore>,
}

impl ImapWatchKit {
    /// duration interval to send heartbeat
    pub const _10_MINS: Duration = Duration::from_secs(10 * 60);
    /// duration interval to check other mailboxes for changes
    pub const _5_MINS: Duration = Duration::from_secs(5 * 60);

    /// Poll every 3 minutes by sending an `EXAMINE` to the INBOX.
    pub fn poll_with_examine(
        mut self,
    ) -> impl futures::stream::Stream<Item = Result<BackendEvent>> {
        try_fn_stream(|emitter| async move {
            log::trace!("{conn_id}: poll with examine", conn_id = self.conn.id);
            let (mailbox_hash, mailboxes) = self.initialize_inbox().await?;
            let Self {
                mut conn,
                main_conn,
                uid_store,
            } = self;
            let select_response = conn.examine_mailbox(mailbox_hash, true).await?;
            {
                let mut mismatch = false;
                if let Some(uidvalidity) = select_response.uidvalidity {
                    let mut uidvalidities = uid_store.uidvalidity.lock().unwrap();

                    if let Some(v) = uidvalidities.get(&mailbox_hash) {
                        mismatch = *v != uidvalidity;
                    }
                    uidvalidities.insert(mailbox_hash, uidvalidity);
                }
                if mismatch {
                    emitter
                        .emit(
                            RefreshEvent {
                                account_hash: uid_store.account_hash,
                                mailbox_hash,
                                kind: RefreshEventKind::Rescan,
                            }
                            .into(),
                        )
                        .await;
                }
            }
            let mut last_heartbeat = Instant::now();
            let mut all_mailboxes = last_heartbeat;
            loop {
                let now = Instant::now();
                if now.duration_since(last_heartbeat) >= Self::_10_MINS {
                    // Heartbeat timeout
                    Self::send_inactivity_heartbeat(&main_conn).await?;
                    last_heartbeat = now;
                }
                if now.duration_since(all_mailboxes) >= Self::_5_MINS {
                    // Time to poll all inboxes
                    for (h, mailbox) in &mailboxes {
                        if *h == mailbox_hash {
                            continue;
                        }

                        if let Some(ev) = examine_updates(Clone::clone(mailbox), &mut conn).await? {
                            emitter.emit(ev).await;
                        }
                    }
                    all_mailboxes = now;
                }
                if let Some(ev) =
                    examine_updates(Clone::clone(&mailboxes[&mailbox_hash]), &mut conn).await?
                {
                    emitter.emit(ev).await;
                }
                //[ref:FIXME]: make sleep duration configurable
                smol::Timer::after(Duration::from_secs(3 * 60)).await;
            }
        })
    }

    /// `IDLE`s on `INBOX` and every `~5` minutes wakes up and poll the rest
    pub fn idle(mut self) -> impl futures::stream::Stream<Item = Result<BackendEvent>> {
        try_fn_stream(|emitter| async move {
            log::trace!("{conn_id}: IDLE", conn_id = self.conn.id);
            let (mailbox_hash, mailboxes) = self.initialize_inbox().await?;
            let Self {
                mut conn,
                main_conn,
                uid_store,
            } = self;
            let select_response = conn.examine_mailbox(mailbox_hash, true).await?;
            {
                let mut mismatch = false;
                if let Some(uidvalidity) = select_response.uidvalidity {
                    let mut uidvalidities = uid_store.uidvalidity.lock().unwrap();

                    if let Some(v) = uidvalidities.get(&mailbox_hash) {
                        mismatch = *v != uidvalidity;
                    }
                    uidvalidities.insert(mailbox_hash, uidvalidity);
                }
                if mismatch {
                    emitter
                        .emit(
                            RefreshEvent {
                                account_hash: uid_store.account_hash,
                                mailbox_hash,
                                kind: RefreshEventKind::Rescan,
                            }
                            .into(),
                        )
                        .await;
                }
            }
            let mut idle_tag = conn.send_command(CommandBody::Idle).await?;
            let mut blockn = ImapBlockingConnection::from(conn);
            let mut watch = Instant::now();
            let mut events = vec![];
            loop {
                if !events.is_empty() {
                    let events = BackendEvent::flatten(std::mem::take(&mut events));
                    for ev in events {
                        emitter.emit(ev).await;
                    }
                }
                let mut lines = match timeout(Some(Self::_10_MINS), blockn.read_lines()).await {
                    Ok(Some(lines)) => lines,
                    Ok(None) => {
                        log::trace!(
                            "{conn_id}: IDLE connection dropped: {err:?}",
                            conn_id = blockn.conn.id,
                            err = blockn.err()
                        );
                        return Ok(());
                    }
                    Err(_) => {
                        // Heartbeat timeout
                        Self::send_inactivity_heartbeat(&main_conn).await?;
                        vec![]
                    }
                };
                let now = Instant::now();
                if now.duration_since(watch) >= Self::_5_MINS {
                    /* Time to poll all inboxes */
                    let mut main_conn_lck = main_conn.lock().await?;
                    for (_h, mailbox) in mailboxes.clone() {
                        if let Some(ev) = examine_updates(mailbox, &mut main_conn_lck).await? {
                            events.push(ev);
                        }
                    }
                    watch = now;
                }
                use imap_codec::{decode::Decoder as _, ResponseCodec};
                let codec = ResponseCodec::new();
                if lines
                    .split_rn()
                    .filter(|l| {
                        !l.starts_with(b"+ ")
                            && !l.starts_with(b"* ok")
                            && !l.starts_with(b"* ok")
                            && !l.starts_with(b"* Ok")
                            && !l.starts_with(b"* OK")
                    })
                    .count()
                    == 0
                {
                    continue;
                }
                {
                    blockn.conn.state.forward_untagged_responses = Some(vec![]);
                    blockn.conn.send_raw(b"DONE").await?;
                    blockn
                        .conn
                        .read_response(idle_tag)
                        .await?
                        .chain_err_kind(ErrorKind::None)?;
                    log::trace!(
                        "{conn_id}: lines from IDLE: {lines:?}",
                        conn_id = blockn.conn.id,
                        lines = String::from_utf8_lossy(&lines)
                    );
                    while !lines.is_empty() {
                        use imap_types::response::{Response, Status};
                        match codec.decode(&lines) {
                            Ok((rest, response)) => {
                                match response {
                                    Response::CommandContinuationRequest(_) => {}
                                    Response::Data(data) => {
                                        blockn.conn.state.process(data).await?;
                                    }
                                    Response::Status(Status::Untagged(status)) => {
                                        blockn
                                            .conn
                                            .state
                                            .process_code(status.code.as_ref(), &status.text)
                                            .await?;
                                    }
                                    Response::Status(Status::Bye(bye)) => {
                                        return Err(Error::new("Disconnected")
                                            .set_details(format!("{bye:?}")));
                                    }
                                    Response::Status(Status::Tagged(_)) => {
                                        unreachable!();
                                    }
                                };
                                let until = lines.len() - rest.len();
                                lines.drain(..until);
                            }
                            Err(imap_codec::decode::ResponseDecodeError::Incomplete) => {
                                break;
                            }
                            Err(other) => {
                                log::debug!(
                                    "{conn_id}: could not decode {lines:?}: {other:?}",
                                    conn_id = blockn.conn.id,
                                    lines = String::from_utf8_lossy(&lines)
                                );
                                return Err(Error::new("Disconnected").set_details(format!(
                                    "Got unexpected error while decoding IDLE response {lines}: \
                                     {other:?}",
                                    lines = String::from_utf8_lossy(&lines)
                                )));
                            }
                        }
                    }
                    if let Some((mailbox_hash, true)) =
                        blockn.conn.state.current_mailbox.mailbox_hash().map(|h| {
                            (
                                h,
                                blockn
                                    .conn
                                    .state
                                    .msn_index
                                    .entry(*h)
                                    .or_default()
                                    .needs_refresh(),
                            )
                        })
                    {
                        let mailbox_hash = *mailbox_hash;
                        blockn
                            .conn
                            .state
                            .todos
                            .push_back(ImapTodo::RefreshMsn { mailbox_hash });
                    }
                    while let Some(todo) = blockn.conn.state.todos.pop_front() {
                        match todo {
                            ImapTodo::RefreshMsn { mailbox_hash } => {
                                blockn.conn.create_uid_msn_cache(mailbox_hash).await?;
                            }
                            ImapTodo::Exists {
                                mailbox_hash,
                                exists,
                            } => {
                                if let Some(event) =
                                    blockn.conn.process_exists(mailbox_hash, exists).await?
                                {
                                    events.push(event);
                                }
                            }
                        }
                    }
                    if let Some(untagged_responses) =
                        blockn.conn.state.forward_untagged_responses.take()
                    {
                        if let Ok(bev) = untagged_responses.try_into() {
                            events.push(bev);
                        }
                    }
                    idle_tag = blockn.conn.send_command(CommandBody::Idle).await?;
                }
            }
        })
    }

    /// Send a `NOOP` to main IMAP connections to reset the inactivity timer on the server side.
    async fn send_inactivity_heartbeat(main_conn: &ConnectionMutex) -> Result<()> {
        // Try locking each connection (main/pool connections) opportunistically without
        // blocking, because if they are locked, they must be active and therefore need no NOOP
        // to reset the inactivity timer on the server side.
        if let Some(mut guard) = main_conn.inner.try_lock() {
            let response = async {
                let tag = guard.send_command(CommandBody::Noop).await?;
                guard
                    .read_response(tag)
                    .await?
                    .chain_err_kind(ErrorKind::None)
            }
            .await;
            if let Err(err) = response {
                log::debug!(
                    "{conn_id}: 10 mins timeout main_conn responded to heartbeat message (NOOP) \
                     with: {err:?}",
                    conn_id = guard.id,
                );
            }
        }

        for (i, pooled_conn) in main_conn.pool.iter().enumerate() {
            if let Some(mut guardopt) = pooled_conn.try_lock() {
                if let Some(guard) = guardopt.as_mut() {
                    let response = async {
                        let tag = guard.send_command(CommandBody::Noop).await?;
                        guard
                            .read_response(tag)
                            .await?
                            .chain_err_kind(ErrorKind::None)
                    }
                    .await;
                    if let Err(err) = response {
                        log::debug!(
                            "{conn_id}: 10 mins timeout pooled_conn #{i} responded to heartbeat \
                             message (NOOP) with: {err:?}",
                            conn_id = guard.id,
                        );
                    }
                }
            }
        }
        Ok(())
    }

    /// Discovers Inbox and gets the list of mailboxes.
    async fn initialize_inbox(
        &mut self,
    ) -> Result<(MailboxHash, HashMap<MailboxHash, ImapMailbox>)> {
        self.conn.connect().await?;
        let mailbox: ImapMailbox = {
            let mut retries = 0;
            loop {
                let inbox = self
                    .uid_store
                    .mailboxes
                    .lock()
                    .await
                    .values()
                    .find(|f| {
                        f.parent.is_none() && (f.special_usage() == SpecialUsageMailbox::Inbox)
                    })
                    .cloned();
                match inbox {
                    Some(mailbox) => break mailbox,
                    None if retries >= 10 => {
                        return Err(Error::new(
                            "INBOX mailbox not found in local mailbox index. the connection might \
                             have not parsed the IMAP mailboxes correctly",
                        )
                        .set_kind(ErrorKind::TimedOut));
                    }
                    None => {
                        smol::Timer::after(Duration::from_millis(
                            retries * (4 * crate::utils::random::random_u8() as u64),
                        ))
                        .await;
                        retries += 1;
                    }
                }
            }
        };
        let mailbox_hash = mailbox.hash();
        self.conn.create_uid_msn_cache(mailbox_hash).await?;
        let mailboxes: HashMap<MailboxHash, ImapMailbox> = {
            let mailboxes_lck =
                timeout(self.uid_store.timeout, self.uid_store.mailboxes.lock()).await?;
            mailboxes_lck.clone()
        };

        Ok((mailbox_hash, mailboxes))
    }
}

pub async fn examine_updates(
    mailbox: ImapMailbox,
    conn: &mut ImapConnection,
) -> Result<Option<BackendEvent>> {
    fn runtime_cached_state(
        conn: &ImapConnection,
        mailbox_hash: &MailboxHash,
    ) -> Option<CachedState> {
        Some(CachedState {
            cached_uidvalidity: *conn
                .state
                .uid_store
                .uidvalidity
                .lock()
                .unwrap()
                .get(mailbox_hash)?,
            lastseenuid: *conn.state.msn_index.get(mailbox_hash)?.values().last()?,
            cached_highestmodseq: conn
                .state
                .uid_store
                .highestmodseqs
                .lock()
                .unwrap()
                .get(mailbox_hash)
                .copied(),
        })
    }
    if mailbox.no_select {
        return Ok(None);
    }
    let mailbox_hash = mailbox.hash();
    let Some(cached_state) = (match conn.state.uid_store.mailbox_state(mailbox_hash) {
        Ok(Some(v)) => Some(v),
        _ => runtime_cached_state(conn, &mailbox_hash),
    }) else {
        return Ok(None);
    };
    log::trace!(
        "{conn_id}: examining mailbox {mailbox_hash:?} {mailbox_path:?}",
        conn_id = conn.id,
        mailbox_path = mailbox.path()
    );
    let select_response = conn.init_mailbox(mailbox_hash).await?;
    if let Some(new_envelopes) = conn.resync(mailbox_hash, cached_state).await? {
        return Ok(new_envelopes
            .into_iter()
            .map(|env| RefreshEvent {
                mailbox_hash,
                account_hash: conn.state.uid_store.account_hash,
                kind: RefreshEventKind::Create(Box::new(env)),
            })
            .collect::<Vec<_>>()
            .try_into()
            .ok());
    }

    if let Some(uidvalidity) = select_response.uidvalidity {
        let mut uidvalidities = conn.state.uid_store.uidvalidity.lock().unwrap();

        if let Some(v) = uidvalidities.get(&mailbox_hash) {
            if *v != uidvalidity {
                return Ok(Some(
                    RefreshEvent {
                        account_hash: conn.state.uid_store.account_hash,
                        mailbox_hash,
                        kind: RefreshEventKind::Rescan,
                    }
                    .into(),
                ));
            }
        } else {
            uidvalidities.insert(mailbox_hash, uidvalidity);
        }
    }

    let current_exists: u32 = mailbox
        .counters
        .lock()
        .unwrap()
        .total
        .len()
        .try_into()
        .unwrap();
    if mailbox.is_cold() {
        // Mailbox hasn't been loaded yet
        let has_list_status: bool = conn
            .state
            .uid_store
            .capabilities
            .lock()
            .unwrap()
            .contains(&Capability::from(Atom::unvalidated("LIST-STATUS")));
        if has_list_status {
            // [ref:TODO]: (#222) imap-codec does not support "LIST Command Extensions" currently.
            let tag = conn
                .send_command_raw(b"LIST \"\" \"*\" RETURN (STATUS (MESSAGES UNSEEN))")
                .await?;
            conn.read_response(tag)
                .await?
                .chain_err_kind(ErrorKind::None)?;
        } else {
            let tag = conn
                .send_command(CommandBody::search(None, SearchKey::Unseen.into(), false))
                .await?;
            conn.read_response(tag)
                .await?
                .chain_err_kind(ErrorKind::None)?;
            let (numbers, _modseq) = conn.state.last_search_results.take().unwrap_or_default();
            let unseen_count = numbers.len();
            let mut counters = mailbox.counters.lock().unwrap();
            counters.total.clear();
            counters
                .total
                .set_not_yet_seen(select_response.exists as usize);
            counters.unseen.clear();
            counters.unseen.set_not_yet_seen(unseen_count);
        }
        mailbox.set_warm(true);
        return Ok(None);
    }

    if select_response.recent > 0 {
        /* UID SEARCH RECENT */
        let tag = conn
            .send_command(CommandBody::search(None, SearchKey::Recent.into(), true))
            .await?;
        conn.read_response(tag)
            .await?
            .chain_err_kind(ErrorKind::None)?;
        let (numbers, _modseq) = conn.state.last_search_results.take().unwrap_or_default();
        let Ok(numbers) = SequenceSet::try_from(numbers) else {
            return Ok(None);
        };
        if conn.state.forward_untagged_responses.is_none() {
            conn.state.forward_untagged_responses = Some(vec![]);
        }
        let tag = conn
            .send_command(CommandBody::fetch(
                numbers.clone(),
                common_data_items(),
                true,
            )?)
            .await?;
        conn.read_response(tag)
            .await?
            .chain_err_kind(ErrorKind::None)?;
    } else if select_response.exists > current_exists {
        let min = NonZeroU32::new(current_exists).unwrap_or(NonZeroU32::MIN);

        if conn.state.forward_untagged_responses.is_none() {
            conn.state.forward_untagged_responses = Some(vec![]);
        }
        let tag = conn
            .send_command(CommandBody::fetch(min.., common_data_items(), false)?)
            .await?;
        conn.read_response(tag)
            .await?
            .chain_err_kind(ErrorKind::None)?;
    } else {
        return Ok(None);
    };

    let events = conn
        .state
        .forward_untagged_responses
        .take()
        .unwrap_or_default();
    Ok(events.try_into().ok())
}
