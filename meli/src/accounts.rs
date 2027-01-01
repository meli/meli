/*
 * meli - accounts module.
 *
 * Copyright 2017 Manos Pitsidianakis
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

//! Account management from user configuration.

use std::{
    collections::{BTreeMap, HashMap, HashSet, VecDeque},
    convert::TryFrom as _,
    future::Future,
    ops::{Index, IndexMut},
    path::{Path, PathBuf},
    pin::Pin,
    process::{Command, Stdio},
    sync::{Arc, Mutex},
    time::{Duration, Instant},
};

use futures::{future::FutureExt as _, stream::StreamExt as _};
use indexmap::IndexMap;
use melib::{
    backends::{prelude::*, Backends},
    contacts::{backend::ContactBackend, Contacts},
    error::{Error, ErrorKind, NetworkErrorKind, Result},
    thread::Threads,
    utils::{fnmatch::Fnmatch as _, futures::sleep, random, shellexpand::ShellExpandTrait as _},
    SortField, SortOrder,
};

#[cfg(feature = "sqlite3")]
use crate::command::actions::AccountAction;
use crate::{
    conf::{data_types::SearchBackend, AccountConf, FileMailboxConf},
    jobs::{IsAsync, JobId, JoinHandle},
    state::MainLoopHandler,
    types::{File, ForkedProcess, NotificationType, StatusEvent, ThreadEvent, UIEvent},
};

mod backend_ops;
mod contacts;
mod jobs;
mod mailbox;
mod mailbox_ops;
#[cfg(test)]
mod tests;

pub use jobs::*;
pub use mailbox::*;

#[macro_export]
macro_rules! try_recv_timeout {
    ($oneshot:expr) => {{
        const _3_MS: std::time::Duration = std::time::Duration::from_millis(3);
        let now = std::time::Instant::now();
        let mut res = Ok(None);
        while now + _3_MS >= std::time::Instant::now() {
            res = $oneshot.try_recv().map_err(|_| Error::new("cancelled"));
            if res.as_ref().map(|r| r.is_some()).unwrap_or(false) || res.is_err() {
                break;
            }
        }
        res
    }};
}

#[macro_export]
macro_rules! is_variant {
    ($n:ident, $($var:tt)+) => {
        #[inline]
        pub fn $n(&self) -> bool {
            matches!(self, Self::$($var)*)
        }
    };
}

#[derive(Clone, Debug, Default)]
pub enum IsOnline {
    #[default]
    Uninit,
    True,
    Err {
        value: Error,
        retry: RetryPolicy,
    },
}

#[derive(Clone, Debug)]
pub enum RetryPolicy {
    Backoff {
        start: Instant,
        duration: Duration,
        retries: u8,
    },
    CircuitBreaker {
        start: Instant,
        duration: Duration,
    },
}

impl Default for RetryPolicy {
    fn default() -> Self {
        let start = Instant::now();
        let retries = 3;
        let duration =
            Duration::from_millis(u64::from(retries) * (8 * u64::from(random::random_u8())));
        Self::Backoff {
            start,
            duration,
            retries,
        }
    }
}

impl RetryPolicy {
    pub fn wait(&mut self, force: bool) -> Option<Duration> {
        match self {
            Self::Backoff {
                start,
                duration,
                retries: 0,
            } => {
                let now = Instant::now();
                if let Some(elapsed) = now.checked_duration_since(*start) {
                    if elapsed <= *duration && !force {
                        return Some(*duration - elapsed);
                    }
                }
                let duration = self.advance(now);
                if force {
                    None
                } else {
                    Some(duration)
                }
            }
            Self::Backoff {
                start,
                retries: _,
                ref duration,
            } => {
                let now = Instant::now();
                if let Some(elapsed) = now.checked_duration_since(*start) {
                    if elapsed <= *duration && !force {
                        return Some(*duration - elapsed);
                    }
                }
                let duration = self.advance(now);
                if force {
                    None
                } else {
                    Some(duration)
                }
            }
            Self::CircuitBreaker {
                start,
                ref duration,
            } => {
                let now = Instant::now();
                if let Some(elapsed) = now.checked_duration_since(*start) {
                    if elapsed <= *duration && !force {
                        return Some(*duration - elapsed);
                    }
                }
                let duration = self.advance(now);
                if force {
                    None
                } else {
                    Some(duration)
                }
            }
        }
    }

    pub fn advance(&mut self, now: Instant) -> Duration {
        match self {
            Self::Backoff {
                start: _,
                duration: _,
                retries: 0,
            } => {
                let duration = Duration::from_secs(30);
                *self = Self::CircuitBreaker {
                    start: now,
                    duration,
                };
                duration
            }
            Self::Backoff {
                ref mut start,
                ref mut retries,
                ref mut duration,
            } => {
                *start = now;
                let oldval = *retries;
                *retries -= 1;
                *duration =
                    Duration::from_millis(u64::from(oldval) * (8 * u64::from(random::random_u8())));
                *duration
            }
            Self::CircuitBreaker {
                start: _,
                duration: _,
            } => {
                *self = Self::default();
                let (Self::Backoff { duration, .. } | Self::CircuitBreaker { duration, .. }) = self;
                *duration
            }
        }
    }
}

impl IsOnline {
    is_variant! { is_uninit, Uninit }
    is_variant! { is_true, True }
    is_variant! { is_err, Err { .. } }

    fn set_err(&mut self, err: Error) {
        if let Self::Err { ref mut value, .. } = self {
            *value = err;
        } else {
            *self = Self::Err {
                value: err,
                retry: RetryPolicy::default(),
            };
        }
    }
}

#[derive(Debug)]
pub struct Account {
    pub name: Arc<str>,
    pub hash: AccountHash,
    pub is_online: IsOnline,
    pub mailbox_entries: IndexMap<MailboxHash, MailboxEntry>,
    pub mailboxes_order: Vec<MailboxHash>,
    pub tree: Vec<MailboxNode>,
    pub collection: Collection,
    pub contacts: Contacts,
    pub contact_backends:
        IndexMap<Arc<melib::contacts::ContactBackendID>, Arc<Mutex<Box<dyn ContactBackend>>>>,
    pub settings: AccountConf,
    pub backend: Arc<Mutex<Box<dyn MailBackend>>>,

    pub main_loop_handler: MainLoopHandler,
    pub active_jobs: HashMap<JobId, JobRequest>,
    pub active_job_instants: BTreeMap<Instant, JobId>,
    pub event_queue: IndexMap<MailboxHash, VecDeque<RefreshEventKind>>,
    pub backend_capabilities: MailBackendCapabilities,
    pub component_states: IndexMap<String, serde_json::Value>,
}

impl Drop for Account {
    fn drop(&mut self) {
        #[expect(clippy::print_stderr)]
        if let Err(err) = self.write_default_address_book_to_disk() {
            eprintln!("Could not flush contacts to disk: {err}");
        }
    }
}

impl Account {
    pub fn new(
        hash: AccountHash,
        name: String,
        mut settings: AccountConf,
        map: &Backends,
        main_loop_handler: MainLoopHandler,
        event_consumer: BackendEventConsumer,
    ) -> Result<Self> {
        let name: Arc<str> = name.into();
        let s = settings.clone();
        let mut backend = map.get(&settings.account().format)(
            settings.account(),
            (Box::new(move |path: &str| {
                // disjoint-capture-in-closures
                let _ = &s;
                s.account.subscribed_mailboxes.is_empty()
                    || (s.mailbox_confs.contains_key(path)
                        && s.mailbox_confs[path].mailbox_conf().subscribe.is_true())
                    || s.account
                        .subscribed_mailboxes
                        .iter()
                        .any(|m| path.fnmatches(m))
            }) as Box<dyn Fn(&str) -> bool + Send + Sync>)
                .into(),
            event_consumer,
        )?;

        if settings.conf.search_backend == SearchBackend::Auto {
            if backend.capabilities().supports_search {
                settings.conf.search_backend = SearchBackend::None;
            } else {
                #[cfg(feature = "sqlite3")]
                {
                    settings.conf.search_backend = SearchBackend::Sqlite3;
                }
                #[cfg(not(feature = "sqlite3"))]
                {
                    settings.conf.search_backend = SearchBackend::None;
                }
            }
        }

        let mut active_jobs = HashMap::default();
        let mut active_job_instants = BTreeMap::default();
        if let Ok(mailboxes_job) = backend.mailboxes() {
            if let Ok(online_job) = backend.is_online() {
                let handle = main_loop_handler.job_executor.spawn(
                    format!("{name}:list-mailboxes").into(),
                    online_job.then(|_| mailboxes_job),
                    if backend.capabilities().is_async {
                        IsAsync::Async
                    } else {
                        IsAsync::Blocking
                    },
                );
                let job_id = handle.job_id;
                active_jobs.insert(
                    job_id,
                    JobRequest::Mailbox(MailboxJobRequest::Mailboxes { handle }),
                );
                active_job_instants.insert(Instant::now(), job_id);
                main_loop_handler.send(ThreadEvent::UIEvent(UIEvent::StatusEvent(
                    StatusEvent::NewJob(job_id),
                )));
            }
        }

        #[cfg(feature = "sqlite3")]
        if settings.conf.search_backend == SearchBackend::Sqlite3 {
            let db_path = match crate::sqlite3::AccountCache::db_path(&name) {
                Err(err) => {
                    main_loop_handler.send(ThreadEvent::UIEvent(UIEvent::Notification {
                        title: format!(
                            "Error with setting up an sqlite3 search database for account `{name}`"
                        )
                        .into(),

                        body: None,
                        kind: NotificationType::Error(err.kind),
                        source: Some(err),
                    }));
                    None
                }
                Ok(path) => path,
            };
            if let Some(db_path) = db_path {
                if !matches!(db_path.try_exists(), Ok(true)) {
                    log::info!(
                        "An sqlite3 search database for account `{}` seems to be missing, a new \
                         one will be created",
                        name
                    );
                    main_loop_handler.send(ThreadEvent::UIEvent(UIEvent::Action(
                        (name.clone(), AccountAction::ReIndex).into(),
                    )));
                }
            }
        }

        let component_states = xdg::BaseDirectories::with_profile("meli", name.as_ref())
            .ok()
            .and_then(|d| d.place_state_file("component_states.json").ok())
            .and_then(|path| {
                let file = std::fs::File::open(path).ok()?;
                let reader = std::io::BufReader::new(file);
                serde_json::from_reader::<_, IndexMap<String, serde_json::Value>>(reader).ok()
            })
            .unwrap_or_default();
        let mut ret = Self {
            hash,
            name,
            is_online: if !backend.capabilities().is_remote {
                IsOnline::True
            } else {
                IsOnline::Uninit
            },
            mailbox_entries: Default::default(),
            mailboxes_order: Default::default(),
            tree: Default::default(),
            contacts: Contacts::new(settings.account().name.clone()),
            contact_backends: IndexMap::default(),
            collection: backend.collection(),
            settings,
            main_loop_handler,
            active_jobs,
            active_job_instants,
            event_queue: IndexMap::default(),
            backend_capabilities: backend.capabilities(),
            backend: Arc::new(Mutex::new(backend)),
            component_states,
        };
        ret.init_contacts();
        Ok(ret)
    }

    fn init(&mut self, mut ref_mailboxes: HashMap<MailboxHash, Mailbox>) -> Result<()> {
        self.backend_capabilities = self.backend.lock().unwrap().capabilities();
        let mut mailbox_entries: IndexMap<MailboxHash, MailboxEntry> =
            IndexMap::with_capacity_and_hasher(ref_mailboxes.len(), Default::default());
        let mut mailboxes_order: Vec<MailboxHash> = Vec::with_capacity(ref_mailboxes.len());

        /* Keep track of which mailbox config values we encounter in the actual
         * mailboxes returned by the backend. For each of the actual
         * mailboxes, delete the key from the hash set. If any are left, they
         * are misconfigurations (eg misspelling) and a warning is shown to the
         * user */
        let mut mailbox_conf_hash_set = self
            .settings
            .mailbox_confs
            .keys()
            .cloned()
            .collect::<HashSet<String>>();
        let mut default_mailbox = self
            .settings
            .conf
            .default_mailbox
            .clone()
            .into_iter()
            .collect::<HashSet<String>>();
        for f in ref_mailboxes.values_mut() {
            if default_mailbox.remove(f.path()) {
                self.settings.default_mailbox = Some(f.hash());
            }
            if let Some(conf) = self.settings.mailbox_confs.get_mut(f.path()) {
                mailbox_conf_hash_set.remove(f.path());
                if let Some(override_usage) = conf.mailbox_conf.usage {
                    let _ = f.set_special_usage(override_usage);
                } else {
                    conf.mailbox_conf.usage = if f.special_usage() != SpecialUsageMailbox::Normal {
                        Some(f.special_usage())
                    } else {
                        let tmp = SpecialUsageMailbox::detect_usage(f.name());
                        if let Some(tmp) = tmp.filter(|&v| v != SpecialUsageMailbox::Normal) {
                            let _ = f.set_special_usage(tmp);
                        }
                        tmp
                    };
                }
                match conf.mailbox_conf.usage {
                    Some(SpecialUsageMailbox::Sent) => {
                        self.settings.sent_mailbox = Some(f.hash());
                    }
                    None if f.special_usage() == SpecialUsageMailbox::Sent => {
                        self.settings.sent_mailbox = Some(f.hash());
                    }
                    _ => {}
                }
                mailbox_entries.insert(
                    f.hash(),
                    MailboxEntry::new(
                        MailboxStatus::None,
                        f.path().to_string(),
                        f.clone(),
                        conf.clone(),
                    ),
                );
            } else {
                let mut new = FileMailboxConf::default();
                new.mailbox_conf.usage = if f.special_usage() != SpecialUsageMailbox::Normal {
                    Some(f.special_usage())
                } else {
                    let tmp = SpecialUsageMailbox::detect_usage(f.name());
                    if let Some(tmp) = tmp.filter(|&v| v != SpecialUsageMailbox::Normal) {
                        let _ = f.set_special_usage(tmp);
                    }
                    tmp
                };
                if new.mailbox_conf.usage == Some(SpecialUsageMailbox::Sent) {
                    self.settings.sent_mailbox = Some(f.hash());
                }

                mailbox_entries.insert(
                    f.hash(),
                    MailboxEntry::new(MailboxStatus::None, f.path().to_string(), f.clone(), new),
                );
            }
        }

        if !mailbox_conf_hash_set.is_empty() {
            let mut mailbox_comma_sep_list_string = mailbox_entries
                .values()
                .map(|e| e.name.as_str())
                .fold(String::new(), |mut acc, el| {
                    acc.push('`');
                    acc.push_str(el);
                    acc.push('`');
                    acc.push_str(", ");
                    acc
                });
            mailbox_comma_sep_list_string
                .drain(mailbox_comma_sep_list_string.len().saturating_sub(2)..);
            log::warn!(
                "Account `{name}` mailboxes `{mailbox_conf_hash_set:?}` configured but not \
                 present in account's mailboxes. Are they misspelled? Account `{name}` has the \
                 following mailboxes: [{mailbox_comma_sep_list_string}]",
                name = self.name,
            );
            self.main_loop_handler
                .send(ThreadEvent::UIEvent(UIEvent::Notification {
                    title: "Invalid mailbox configuration".into(),
                    source: None,
                    body: Some(
                        format!(
                            "Account `{name}` mailboxes `{mailbox_conf_hash_set:?}` configured \
                             but not present in account's mailboxes. Are they misspelled? Account \
                             `{name}` has the following mailboxes: \
                             [{mailbox_comma_sep_list_string}]",
                            name = self.name,
                        )
                        .into(),
                    ),
                    kind: NotificationType::default(),
                }));
        }

        match self.settings.conf.default_mailbox {
            Some(ref v) if !default_mailbox.is_empty() => {
                let err = Error::new(format!(
                    "Account `{}` has default mailbox set as `{v}` but it doesn't exist",
                    self.name
                ))
                .set_kind(ErrorKind::Configuration);
                self.is_online.set_err(err.clone());
                self.main_loop_handler
                    .send(ThreadEvent::UIEvent(UIEvent::AccountStatusChange(
                        self.hash, None,
                    )));
                return Err(err);
            }
            _ => {}
        }

        let mut tree: Vec<MailboxNode> = Vec::new();
        for (h, f) in ref_mailboxes.iter() {
            if !f.is_subscribed() {
                /* Skip unsubscribed mailbox */
                continue;
            }
            mailbox_entries.entry(*h).and_modify(|entry| {
                if entry.conf.mailbox_conf.autoload
                    || (entry.ref_mailbox.special_usage() == SpecialUsageMailbox::Inbox
                        || entry.ref_mailbox.special_usage() == SpecialUsageMailbox::Sent)
                {
                    let total = entry.ref_mailbox.count().ok().unwrap_or((0, 0)).1;
                    entry.status = MailboxStatus::Parsing(0, total);
                    if let Ok(mailbox_job) = self.backend.lock().unwrap().fetch(*h) {
                        let handle = self.main_loop_handler.job_executor.spawn(
                            format!(
                                "{name}:fetch-mailbox {mbox}",
                                name = self.name,
                                mbox = entry.path
                            )
                            .into(),
                            mailbox_job.into_future(),
                            self.is_async(),
                        );
                        let job_id = handle.job_id;
                        self.main_loop_handler
                            .send(ThreadEvent::UIEvent(UIEvent::StatusEvent(
                                StatusEvent::NewJob(job_id),
                            )));
                        self.active_jobs.insert(
                            job_id,
                            JobRequest::Fetch {
                                mailbox_hash: *h,
                                handle,
                            },
                        );
                        self.active_job_instants.insert(Instant::now(), job_id);
                    }
                }
            });
            self.collection.new_mailbox(*h);
        }

        build_mailboxes_order(&mut tree, &mailbox_entries, &mut mailboxes_order);
        self.mailboxes_order = mailboxes_order;
        self.mailbox_entries = mailbox_entries;
        self.tree = tree;
        Ok(())
    }

    fn consume_refresh_event(
        &mut self,
        event: RefreshEventKind,
        mailbox_hash: MailboxHash,
        ui_events: &mut Vec<UIEvent>,
    ) {
        match event {
            RefreshEventKind::Update(old_hash, envelope) => {
                if !self.collection.contains_key(&old_hash) {
                    self.consume_refresh_event(
                        RefreshEventKind::Create(envelope),
                        mailbox_hash,
                        ui_events,
                    );
                    return;
                }
                #[cfg(feature = "sqlite3")]
                self.update_cached_env(*envelope.clone(), Some(old_hash));
                self.collection.update(old_hash, *envelope, mailbox_hash);
                ui_events.push(UIEvent::EnvelopeUpdate(old_hash));
            }
            RefreshEventKind::NewFlags(env_hash, (flags, tags)) => {
                if !self.collection.contains_key(&env_hash) {
                    return;
                }
                self.collection
                    .envelopes
                    .write()
                    .unwrap()
                    .entry(env_hash)
                    .and_modify(|entry| {
                        entry.tags_mut().clear();
                        entry
                            .tags_mut()
                            .extend(tags.into_iter().map(|h| TagHash::from_bytes(h.as_bytes())));
                        entry.set_flags(flags);
                    });
                #[cfg(feature = "sqlite3")]
                if let Some(env) = {
                    let temp = self
                        .collection
                        .envelopes
                        .read()
                        .unwrap()
                        .get(&env_hash)
                        .cloned();

                    temp
                } {
                    self.update_cached_env(env, None);
                }
                self.collection.update_flags(env_hash, mailbox_hash);
                ui_events.push(UIEvent::EnvelopeUpdate(env_hash));
            }
            RefreshEventKind::Rename(old_hash, new_hash) => {
                log::trace!("rename {} to {}", old_hash, new_hash);
                #[cfg(feature = "sqlite3")]
                self.rename_cached_env(old_hash, new_hash);

                self.collection.rename(old_hash, new_hash, mailbox_hash);
                ui_events.push(UIEvent::EnvelopeRename(old_hash, new_hash));
            }
            RefreshEventKind::Create(envelope) => {
                let env_hash = envelope.hash();
                if self.collection.contains_key(&env_hash)
                    && self
                        .collection
                        .get_mailbox(mailbox_hash)
                        .map(|m| m.contains(&env_hash))
                        .unwrap_or(false)
                {
                    return;
                }
                let (is_seen, is_draft) =
                    { (envelope.is_seen(), envelope.flags().contains(Flag::DRAFT)) };
                let (subject, from) = {
                    (
                        envelope.subject().into_owned(),
                        envelope.field_from_to_string(),
                    )
                };
                #[cfg(feature = "sqlite3")]
                if self.settings.conf.search_backend == SearchBackend::Sqlite3 {
                    let handle = self.main_loop_handler.job_executor.spawn(
                        format!("{name}:sqlite3::insert", name = self.name).into(),
                        crate::sqlite3::AccountCache::insert(
                            self.name.clone(),
                            (*envelope).clone(),
                            self.backend.clone(),
                        ),
                        crate::sqlite3::AccountCache::is_async(),
                    );
                    self.insert_job(
                        handle.job_id,
                        JobRequest::Generic {
                            name: format!(
                                "Update envelope {} in sqlite3 cache",
                                envelope.message_id().display_brackets()
                            )
                            .into(),
                            handle,
                            log_level: LogLevel::TRACE,
                            on_finish: None,
                        },
                    );
                }

                if self.collection.insert(*envelope, mailbox_hash) {
                    /* is a duplicate */
                    return;
                }

                let mbox_update_event = UIEvent::MailboxUpdate((self.hash, mailbox_hash));

                if self.mailbox_entries[&mailbox_hash]
                    .conf
                    .mailbox_conf
                    .ignore
                    .is_true()
                {
                    ui_events.push(mbox_update_event);
                    return;
                }

                {
                    let Some(threads) = self.collection.get_threads(mailbox_hash) else {
                        return;
                    };
                    let Some(thread_node_hash) = threads.envelope_to_thread_node.get(&env_hash)
                    else {
                        return;
                    };
                    let Some(thread) = threads.thread_nodes().get(thread_node_hash) else {
                        return;
                    };
                    let thread = threads.find_group(thread.group);
                    if threads.thread_ref(thread).snoozed() {
                        ui_events.push(mbox_update_event);
                        return;
                    }
                };
                if is_seen || is_draft {
                    ui_events.push(mbox_update_event);
                    return;
                }

                if !matches!(
                    self.mailbox_entries[&mailbox_hash]
                        .ref_mailbox
                        .special_usage(),
                    SpecialUsageMailbox::Normal
                        | SpecialUsageMailbox::Inbox
                        | SpecialUsageMailbox::Flagged
                ) {
                    ui_events.push(mbox_update_event);
                    return;
                }
                self.main_loop_handler
                    .send(ThreadEvent::UIEvent(UIEvent::Notification {
                        title: subject.into(),
                        body: Some(
                            format!(
                                "{from}\n{} | {}",
                                self.name,
                                self.mailbox_entries[&mailbox_hash].name()
                            )
                            .into(),
                        ),
                        source: None,
                        kind: NotificationType::NewMail,
                    }));

                ui_events.push(mbox_update_event);
            }
            RefreshEventKind::Remove(env_hash) => {
                if !self.collection.contains_key(&env_hash) {
                    return;
                }
                #[cfg(feature = "sqlite3")]
                if self.settings.conf.search_backend == SearchBackend::Sqlite3 {
                    let handle = self.main_loop_handler.job_executor.spawn(
                        format!("{name}:sqlite3::remove-envelope", name = self.name).into(),
                        crate::sqlite3::AccountCache::remove(self.name.clone(), env_hash),
                        crate::sqlite3::AccountCache::is_async(),
                    );
                    self.insert_job(
                        handle.job_id,
                        JobRequest::Refresh {
                            mailbox_hash,
                            handle,
                        },
                    );
                }

                let thread_hash = {
                    let Some(threads) = self.collection.get_threads(mailbox_hash) else {
                        return;
                    };
                    let Some(thread_node_hash) = threads.envelope_to_thread_node.get(&env_hash)
                    else {
                        return;
                    };
                    let Some(thread) = threads.thread_nodes().get(thread_node_hash) else {
                        return;
                    };
                    threads.find_group(thread.group)
                };
                self.collection.remove(env_hash, mailbox_hash);
                ui_events.push(UIEvent::EnvelopeRemove(env_hash, thread_hash));
            }
            RefreshEventKind::Rescan => {
                self.watch(None);
            }
            RefreshEventKind::Failure(err) => {
                log::trace!("RefreshEvent Failure: {err}");
                while let Some((job_id, _)) = self.active_jobs.iter().find(|(_, j)| j.is_watch()) {
                    let job_id = *job_id;
                    let j = self.active_jobs.remove(&job_id);
                    drop(j);
                }
                self.watch(None);
                ui_events.push(UIEvent::Notification {
                    title: "Account watch failed".into(),
                    body: None,
                    kind: NotificationType::Error(err.kind),
                    source: Some(err),
                });
            }
            RefreshEventKind::MailboxCreate(_new_mailbox) => {}
            RefreshEventKind::MailboxDelete(_mailbox_hash) => {}
            RefreshEventKind::MailboxRename {
                old_mailbox_hash: _,
                new_mailbox: _,
            } => {}
            RefreshEventKind::MailboxSubscribe(_mailbox_hash) => {}
            RefreshEventKind::MailboxUnsubscribe(_mailbox_hash) => {}
        }
    }

    pub fn consume_refresh_events(
        &mut self,
        events: Vec<RefreshEventKind>,
        mailbox_hash: MailboxHash,
    ) -> Option<Vec<UIEvent>> {
        if !self.mailbox_entries[&mailbox_hash].status.is_available()
            && !self.mailbox_entries[&mailbox_hash].status.is_parsing()
        {
            self.event_queue
                .entry(mailbox_hash)
                .or_default()
                .extend(events);
            return None;
        }

        let mut ui_events = vec![];
        for event in events {
            self.consume_refresh_event(event, mailbox_hash, &mut ui_events);
        }
        // Remove duplicate `MailboxUpdate` events.
        // `ui_events` is not sorted, but for a `RefreshBatch` of events the `Create`
        // events will be in order, causing a lot of consecutive
        // `MailboxUpdate`s  to be placed in `ui_events` which is expensive for
        // listing widgets to process.
        ui_events.dedup_by(|a, b| {
            matches!((a, b), (UIEvent::MailboxUpdate((ref a_h, ref a_m)), UIEvent::MailboxUpdate((ref b_h, ref b_m))) if (a_h, a_m) == (b_h, b_m))
        });
        Some(ui_events)
    }

    pub fn refresh(&mut self, mailbox_hash: MailboxHash) -> Result<()> {
        if !self.mailbox_entries.contains_key(&mailbox_hash) {
            return Err(Error::new("Mailbox not found").set_kind(ErrorKind::NotFound));
        }
        if let Some(ref refresh_command) = self.settings.conf().refresh_command {
            let child = Command::new("sh")
                .args(["-c", refresh_command])
                .stdin(Stdio::null())
                .stdout(Stdio::null())
                .stderr(Stdio::piped())
                .spawn()?;
            self.main_loop_handler
                .send(ThreadEvent::UIEvent(UIEvent::Fork(
                    ForkedProcess::Generic {
                        id: refresh_command.to_string().into(),
                        command: Some(refresh_command.clone().into()),
                        child,
                    },
                )));
        }
        if !matches!(self.is_online, IsOnline::True) {
            self.is_online(true)?;
        }
        let refresh_job = self.backend.lock().unwrap().refresh(mailbox_hash);
        if let Ok(refresh_job) = refresh_job {
            let handle = self.main_loop_handler.job_executor.spawn(
                format!(
                    "{name}:refresh {mbox}",
                    name = self.name,
                    mbox = self.mailbox_entries[&mailbox_hash].path
                )
                .into(),
                refresh_job,
                self.is_async(),
            );
            self.insert_job(
                handle.job_id,
                JobRequest::Refresh {
                    mailbox_hash,
                    handle,
                },
            );
        }
        Ok(())
    }

    pub fn watch(&mut self, wait: Option<Duration>) {
        if self.settings.account().manual_refresh
            || matches!(self.is_online, IsOnline::Err { ref value, ..} if !value.is_recoverable())
        {
            return;
        }

        if !self.active_jobs.values().any(|j| j.is_watch()) {
            match self.backend.lock().unwrap().watch() {
                Ok(fut) => {
                    let fut = async move {
                        if let Some(wait) = wait {
                            sleep(wait).await;
                        }
                        fut.into_future().await
                    };
                    let handle = self.main_loop_handler.job_executor.spawn(
                        format!("{name}:watch", name = self.name).into(),
                        fut,
                        self.is_async(),
                    );
                    self.active_jobs
                        .insert(handle.job_id, JobRequest::Watch { handle });
                }
                Err(err)
                    if err.kind == ErrorKind::NotSupported
                        || err.kind == ErrorKind::NotImplemented => {}
                Err(err) => {
                    self.main_loop_handler
                        .send(ThreadEvent::UIEvent(UIEvent::Notification {
                            title: format!("Account `{}` watch action returned error", self.name)
                                .into(),
                            body: None,
                            kind: NotificationType::Error(err.kind),
                            source: Some(err),
                        }));
                }
            }
        }
    }

    pub fn len(&self) -> usize {
        self.tree.len()
    }

    pub fn is_empty(&self) -> bool {
        self.tree.is_empty()
    }

    pub fn list_mailboxes(&self) -> Vec<MailboxNode> {
        let mut ret = Vec::with_capacity(self.mailbox_entries.len());
        fn rec(node: &MailboxNode, ret: &mut Vec<MailboxNode>) {
            ret.push(node.clone());
            for c in node.children.iter() {
                rec(c, ret);
            }
        }
        for node in &self.tree {
            rec(node, &mut ret);
        }
        ret
    }

    pub fn mailboxes_order(&self) -> &[MailboxHash] {
        &self.mailboxes_order
    }

    pub fn name(&self) -> &str {
        &self.name
    }

    pub fn hash(&self) -> AccountHash {
        self.hash
    }

    pub fn load(
        &mut self,
        mailbox_hash: MailboxHash,
        force: bool,
    ) -> std::result::Result<(), usize> {
        if mailbox_hash.is_null() {
            return Err(0);
        }
        if matches!(self.mailbox_entries[&mailbox_hash].status, MailboxStatus::Failed(ref err) if err.is_recoverable())
        {
            self.mailbox_entries[&mailbox_hash].status = MailboxStatus::None;
        }
        match self.mailbox_entries[&mailbox_hash].status {
            MailboxStatus::Available | MailboxStatus::Parsing(_, _)
                if self
                    .collection
                    .mailboxes
                    .read()
                    .unwrap()
                    .contains_key(&mailbox_hash) =>
            {
                Ok(())
            }
            MailboxStatus::None => {
                if force && !self.active_jobs.values().any(|j| j.is_fetch(mailbox_hash)) {
                    self.mailbox_entries
                        .entry(mailbox_hash)
                        .and_modify(|entry| {
                            entry.status = MailboxStatus::Parsing(0, 0);
                        });
                    let mailbox_job = self.backend.lock().unwrap().fetch(mailbox_hash);
                    match mailbox_job {
                        Ok(mailbox_job) => {
                            let handle = self.main_loop_handler.job_executor.spawn(
                                format!(
                                    "{name}:fetch-mailbox {mbox}",
                                    name = self.name,
                                    mbox = self.mailbox_entries[&mailbox_hash].path
                                )
                                .into(),
                                mailbox_job.into_future(),
                                self.is_async(),
                            );
                            self.insert_job(
                                handle.job_id,
                                JobRequest::Fetch {
                                    mailbox_hash,
                                    handle,
                                },
                            );
                        }
                        Err(err) => {
                            self.mailbox_entries
                                .entry(mailbox_hash)
                                .and_modify(|entry| {
                                    entry.status = MailboxStatus::Failed(err);
                                });
                            self.main_loop_handler
                                .send(ThreadEvent::UIEvent(UIEvent::StartupCheck(mailbox_hash)));
                        }
                    }
                }
                self.collection.new_mailbox(mailbox_hash);
                Err(0)
            }
            _ => Err(0),
        }
    }

    pub fn save_special(
        &mut self,
        bytes: &[u8],
        mailbox_type: SpecialUsageMailbox,
        flags: (Flag, Vec<String>),
    ) -> Result<MailboxHash> {
        let mut saved_at: Option<MailboxHash> = None;
        for mailbox in &[
            self.special_use_mailbox(mailbox_type),
            self.special_use_mailbox(SpecialUsageMailbox::Inbox),
            self.special_use_mailbox(SpecialUsageMailbox::Normal),
        ] {
            if let Some(mailbox_hash) = mailbox {
                if let Err(err) = self.save(bytes, *mailbox_hash, Some(flags.clone())) {
                    log::error!("Could not save in '{}' mailbox: {}", *mailbox_hash, err);
                } else {
                    saved_at = Some(*mailbox_hash);
                    break;
                }
            } else {
                continue;
            }
        }

        if let Some(mailbox_hash) = saved_at {
            Ok(mailbox_hash)
        } else {
            let file = File::create_temp_file(bytes, None, None, Some("eml"), false)?;
            log::trace!("message saved in {}", file.path().display());
            log::info!(
                "Message was stored in {} so that you can restore it manually",
                file.path().display()
            );
            Err(Error::new(format!(
                "Message was stored in {} so that you can restore it manually",
                file.path().display()
            ))
            .set_summary("Could not save in any mailbox"))
        }
    }

    pub fn save(
        &mut self,
        bytes: &[u8],
        mailbox_hash: MailboxHash,
        flags: Option<(Flag, Vec<String>)>,
    ) -> Result<()> {
        if self.settings.account.read_only {
            return Err(Error::new(format!("Account {} is read-only", self.name)));
        }
        let job = self
            .backend
            .lock()
            .unwrap()
            .save(bytes.to_vec(), mailbox_hash, flags)?;

        let handle = self.main_loop_handler.job_executor.spawn(
            format!("{name}:save-envelope", name = self.name).into(),
            job,
            self.is_async(),
        );
        self.insert_job(
            handle.job_id,
            JobRequest::SaveMessage {
                bytes: bytes.to_vec(),
                mailbox_hash,
                handle,
            },
        );
        Ok(())
    }

    pub fn send(
        &mut self,
        message: String,
        send_mail: crate::conf::composing::SendMail,
        #[allow(unused_variables)] complete_in_background: bool,
    ) -> Result<Option<JoinHandle<Result<()>>>> {
        use std::io::Write as _;

        use crate::conf::composing::SendMail;
        match send_mail {
            SendMail::ShellCommand(ref command) => {
                if command.is_empty() {
                    return Err(Error::new(
                        "send_mail shell command configuration value is empty",
                    ));
                }
                let mut msmtp = Command::new("sh")
                    .args(["-c", command])
                    .stdin(Stdio::piped())
                    .stdout(Stdio::piped())
                    .stderr(Stdio::piped())
                    .spawn()
                    .expect("Failed to start mailer command");
                {
                    let stdin = msmtp.stdin.as_mut().expect("failed to open stdin");
                    stdin
                        .write_all(message.as_bytes())
                        .expect("Failed to write to stdin");
                }
                let output = msmtp.wait().expect("Failed to wait on mailer");
                if output.success() {
                    log::trace!("Message sent");
                } else {
                    let error_message = if let Some(exit_code) = output.code() {
                        format!(
                            "Could not send e-mail using `{command}`: Process exited with \
                             {exit_code}"
                        )
                    } else {
                        format!(
                            "Could not send e-mail using `{command}`: Process was killed by signal"
                        )
                    };
                    log::error!("{}", error_message);
                    return Err(Error::new(error_message).set_summary("Message not sent"));
                }
                Ok(None)
            }
            #[cfg(feature = "smtp")]
            SendMail::Smtp(conf) => {
                let handle = self.main_loop_handler.job_executor.spawn(
                    format!("{name}:smtp", name = self.name).into(),
                    async move {
                        let mut smtp_connection =
                            melib::smtp::SmtpConnection::new_connection(conf).await?;
                        smtp_connection.mail_transaction(&message, None).await
                    },
                    IsAsync::Async,
                );
                if complete_in_background {
                    self.insert_job(handle.job_id, JobRequest::SendMessageBackground { handle });
                    return Ok(None);
                } else {
                    self.insert_job(handle.job_id, JobRequest::SendMessage);
                }
                Ok(Some(handle))
            }
            SendMail::ServerSubmission => {
                if self.backend_capabilities.supports_submission {
                    let job = self
                        .backend
                        .lock()
                        .unwrap()
                        .submit(message.into_bytes(), None)?;

                    let handle = self.main_loop_handler.job_executor.spawn(
                        format!("{name}:server-submission", name = self.name).into(),
                        job,
                        self.is_async(),
                    );
                    self.insert_job(handle.job_id, JobRequest::SendMessageBackground { handle });
                    return Ok(None);
                }
                Err(Error::new("Server does not support submission")
                    .set_summary("Message not sent"))
            }
        }
    }

    pub fn send_async(
        &self,
        send_mail: crate::conf::composing::SendMail,
    ) -> impl FnOnce(Arc<String>) -> Pin<Box<dyn Future<Output = Result<()>> + Send>> + Send {
        let capabilities = self.backend_capabilities.clone();
        let backend = self.backend.clone();
        move |message: Arc<String>| -> Pin<Box<dyn Future<Output = Result<()>> + Send>> {
            Box::pin(async move {
                use std::io::Write as _;

                use crate::conf::composing::SendMail;
                match send_mail {
                    SendMail::ShellCommand(ref command) => {
                        if command.is_empty() {
                            return Err(Error::new(
                                "send_mail shell command configuration value is empty",
                            ));
                        }
                        let mut msmtp = Command::new("sh")
                            .args(["-c", command])
                            .stdin(Stdio::piped())
                            .stdout(Stdio::piped())
                            .stderr(Stdio::piped())
                            .spawn()
                            .expect("Failed to start mailer command");
                        {
                            let stdin = msmtp.stdin.as_mut().expect("failed to open stdin");
                            stdin
                                .write_all(message.as_bytes())
                                .expect("Failed to write to stdin");
                        }
                        let output = msmtp.wait().expect("Failed to wait on mailer");
                        if output.success() {
                            log::trace!("Message sent");
                        } else {
                            let error_message = if let Some(exit_code) = output.code() {
                                format!(
                                    "Could not send e-mail using `{command}`: Process exited with \
                                     {exit_code}"
                                )
                            } else {
                                format!(
                                    "Could not send e-mail using `{command}`: Process was killed \
                                     by signal"
                                )
                            };
                            log::error!("{}", error_message);
                            return Err(Error::new(error_message).set_summary("Message not sent"));
                        }
                        Ok(())
                    }
                    #[cfg(feature = "smtp")]
                    SendMail::Smtp(conf) => {
                        let mut smtp_connection =
                            melib::smtp::SmtpConnection::new_connection(conf).await?;
                        smtp_connection
                            .mail_transaction(message.as_str(), None)
                            .await
                    }
                    SendMail::ServerSubmission => {
                        if capabilities.supports_submission {
                            let fut = backend
                                .lock()
                                .unwrap()
                                .submit(message.as_bytes().to_vec(), None)?;
                            fut.await?;
                            return Ok(());
                        }
                        Err(Error::new("Server does not support submission")
                            .set_summary("Message not sent"))
                    }
                }
            })
        }
    }

    #[inline]
    pub fn contains_key(&self, h: EnvelopeHash) -> bool {
        self.collection.contains_key(&h)
    }

    #[inline]
    pub fn envelope_bytes_by_hash(&self, h: EnvelopeHash) -> ResultFuture<Vec<u8>> {
        self.backend.lock().unwrap().envelope_bytes_by_hash(h)
    }

    pub fn special_use_mailbox(&self, special_use: SpecialUsageMailbox) -> Option<MailboxHash> {
        let ret = self
            .mailbox_entries
            .iter()
            .find(|(_, f)| f.conf.mailbox_conf().usage == Some(special_use));
        ret.as_ref().map(|ret| ret.1.ref_mailbox.hash())
    }

    /// Callers should ensure `watch` is called if transitioning from
    /// offline/error to online.
    pub fn is_online(&mut self, force: bool) -> Result<()> {
        let (ret, wait) = match &mut self.is_online {
            IsOnline::Uninit => (Err(Error::new("Attempting connection")), None),
            IsOnline::True if !force => return Ok(()),
            IsOnline::True => (Ok(()), None),
            IsOnline::Err {
                value,
                ref mut retry,
            } => {
                let ret = Err(value.clone());
                if !value.is_recoverable() {
                    return ret;
                }
                let wait = retry.wait(force);
                (ret, wait)
            }
        };
        if force || !self.active_jobs.values().any(JobRequest::is_online) {
            let online_fut = self.backend.lock().unwrap().is_online();
            if let Ok(online_fut) = online_fut {
                let handle = match wait {
                    Some(wait) => self.main_loop_handler.job_executor.spawn(
                        format!("{name}:is-online", name = self.name).into(),
                        async move {
                            sleep(wait).await;
                            online_fut.await
                        },
                        self.is_async(),
                    ),
                    None => self.main_loop_handler.job_executor.spawn(
                        format!("{name}:is-online", name = self.name).into(),
                        online_fut,
                        self.is_async(),
                    ),
                };
                self.insert_job(handle.job_id, JobRequest::IsOnline { handle });
            }
        }
        ret
    }

    pub fn search(
        &self,
        search_term: &str,
        raw_search: bool,
        _sort: (SortField, SortOrder),
        mailbox_hash: MailboxHash,
    ) -> ResultFuture<Vec<EnvelopeHash>> {
        match self.settings.conf.search_backend {
            #[cfg(feature = "sqlite3")]
            SearchBackend::Sqlite3 => Ok(Box::pin(crate::sqlite3::AccountCache::search(
                self.name.clone(),
                melib::search::Query::try_from(search_term)?,
                _sort,
            ))),
            SearchBackend::Auto | SearchBackend::None => {
                if raw_search {
                    self.backend
                        .lock()
                        .unwrap()
                        .raw_search(search_term.into(), Some(mailbox_hash))
                } else if self.backend_capabilities.supports_search {
                    self.backend.lock().unwrap().search(
                        melib::search::Query::try_from(search_term)?,
                        Some(mailbox_hash),
                    )
                } else {
                    use melib::search::QueryTrait as _;
                    let query = melib::search::Query::try_from(search_term)?;
                    let mut ret = Vec::with_capacity(512);
                    let envelopes = self.collection.envelopes.read().unwrap();
                    if let Some(mailbox) = self.collection.get_mailbox(mailbox_hash) {
                        for &env_hash in mailbox.iter() {
                            if let Some(envelope) = envelopes.get(&env_hash) {
                                if envelope.is_match(&query) {
                                    ret.push(env_hash);
                                }
                            }
                        }
                    }
                    Ok(Box::pin(async { Ok(ret) }))
                }
            }
        }
    }

    pub fn default_mailbox(&self) -> Option<MailboxHash> {
        self.settings
            .default_mailbox
            .or_else(|| Some(*self.mailboxes_order.first()?))
    }

    pub fn mailbox_by_path(&self, path: &str) -> Result<MailboxHash> {
        if let Some((mailbox_hash, _)) = self
            .mailbox_entries
            .iter()
            .find(|(_, f)| f.ref_mailbox.path() == path)
        {
            Ok(*mailbox_hash)
        } else {
            use aho_corasick::AhoCorasick;

            let nodes = self
                .list_mailboxes()
                .into_iter()
                .map(|n| (n.hash, n.depth))
                .collect::<IndexMap<MailboxHash, usize>>();
            let mut entries = self
                .mailbox_entries
                .iter()
                .map(|(h, f)| (h, f.ref_mailbox.name(), f.ref_mailbox.path()))
                .collect::<Vec<_>>();
            entries.sort_by_cached_key(|(h, n, p)| {
                (
                    n.len(),
                    nodes.get(*h).cloned().unwrap_or(usize::MAX),
                    *p,
                    *n,
                )
            });
            let patterns = &[path.trim_matches('/')];
            let mut potential_matches = IndexSet::new();
            for (_, _, haystack) in &entries {
                let ac = AhoCorasick::builder()
                    .ascii_case_insensitive(true)
                    .build(patterns)
                    .unwrap();
                if ac.find_iter(haystack).next().is_some() {
                    potential_matches.insert(haystack.to_string());
                }
            }
            const MANAGE_MAILBOXES_TIP: &str = "You can inspect the list of mailbox paths of an \
                                                account with the manage-mailboxes command.";
            let details_msg = if potential_matches.is_empty() {
                Cow::Borrowed(MANAGE_MAILBOXES_TIP)
            } else {
                let mut potential_matches = potential_matches.into_iter().collect::<Vec<_>>();
                let matches_length = potential_matches.len();
                potential_matches.truncate(5);
                Cow::Owned(format!(
                    "Some matching paths that were found: {matches:?}{others}. {tip}",
                    matches = potential_matches,
                    tip = MANAGE_MAILBOXES_TIP,
                    others = if matches_length > 5 {
                        format!(" and {} others", matches_length - 5)
                    } else {
                        String::with_capacity(0)
                    }
                ))
            };

            Err(Error::new("Mailbox with that path not found")
                .set_details(details_msg)
                .set_kind(ErrorKind::NotFound))
        }
    }

    pub fn process_event(&mut self, job_id: &JobId) -> bool {
        self.main_loop_handler
            .send(ThreadEvent::UIEvent(UIEvent::StatusEvent(
                StatusEvent::JobFinished(*job_id),
            )));
        let job_id = *job_id;
        macro_rules! is_canceled {
            ($handle:expr) => {{
                if $handle.is_canceled() {
                    self.main_loop_handler
                        .job_executor
                        .set_job_success(job_id, false);
                    /* canceled */
                    return true;
                }
            }};
        }

        if let Some(mut job) = self.active_jobs.remove(&job_id) {
            macro_rules! try_handle {
                ($handle:ident, $binding:pat => $then:block) => {{
                    try_handle! { $handle, Err(err) => {
                        self.main_loop_handler
                            .job_executor
                            .set_job_success(job_id, false);
                        self.main_loop_handler
                            .send(ThreadEvent::UIEvent(UIEvent::Notification {
                                title: format!("{}: {job} failed", self.name).into(),
                                body: None,
                                kind: NotificationType::Error(err.kind),
                                source: Some(err),
                            }));
                        return true;
                    },
                    $binding => $then
                    }
                }};
                ($handle:ident, Err($err:pat) => $then_err: block, $binding:pat => $then:block) => {{
                    match $handle.try_recv().map_err(Into::into) {
                        Ok(Ok($binding)) => $then,
                        Err($err) | Ok(Err($err)) => $then_err,
                    }
                }};
            }
            match job {
                JobRequest::Mailbox(inner) => {
                    self.process_mailbox_event(job_id, inner);
                    return true;
                }
                JobRequest::Fetch {
                    mailbox_hash,
                    ref mut handle,
                    ..
                } => {
                    match handle.try_recv().map_err(|err| -> Error { err.into() }) {
                        Err(err) => {
                            self.main_loop_handler
                                .job_executor
                                .set_job_success(job_id, false);
                            self.main_loop_handler.send(ThreadEvent::UIEvent(
                                UIEvent::Notification {
                                    title: format!("{}: {job} failed", self.name).into(),
                                    body: None,
                                    kind: NotificationType::Error(err.kind),
                                    source: Some(err),
                                },
                            ));
                            return true;
                        }
                        Ok((None, _)) => {
                            log::trace!("finished in status for {}", mailbox_hash);
                            self.mailbox_entries
                                .entry(mailbox_hash)
                                .and_modify(|entry| {
                                    entry.status = MailboxStatus::Available;
                                });
                            self.main_loop_handler.send(ThreadEvent::UIEvent(
                                UIEvent::MailboxUpdate((self.hash, mailbox_hash)),
                            ));
                            if self.event_queue.contains_key(&mailbox_hash) {
                                for thread_event in ThreadEvent::from_refresh_events(
                                    self.event_queue
                                        .entry(mailbox_hash)
                                        .or_default()
                                        .drain(..)
                                        .map(|kind| RefreshEvent {
                                            account_hash: self.hash,
                                            mailbox_hash,
                                            kind,
                                        }),
                                ) {
                                    self.main_loop_handler.send(thread_event);
                                }
                                self.event_queue.shift_remove(&mailbox_hash);
                            }
                            return true;
                        }
                        Ok((Some(Err(err)), _)) => {
                            self.main_loop_handler
                                .job_executor
                                .set_job_success(job_id, false);
                            self.main_loop_handler.send(ThreadEvent::UIEvent(
                                UIEvent::Notification {
                                    title: format!("{}: could not fetch mailbox", self.name).into(),
                                    body: None,
                                    kind: NotificationType::Error(err.kind),
                                    source: Some(err.clone()),
                                },
                            ));
                            self.mailbox_entries
                                .entry(mailbox_hash)
                                .and_modify(|entry| {
                                    entry.status = if err.is_recoverable() {
                                        MailboxStatus::None
                                    } else {
                                        MailboxStatus::Failed(err)
                                    };
                                });
                            self.main_loop_handler.send(ThreadEvent::UIEvent(
                                UIEvent::MailboxUpdate((self.hash, mailbox_hash)),
                            ));
                            return true;
                        }
                        Ok((Some(Ok(payload)), rest)) => {
                            if !self.mailbox_entries.contains_key(&mailbox_hash) {
                                // Mailbox was deleted
                                return true;
                            }
                            let handle = self.main_loop_handler.job_executor.spawn(
                                format!(
                                    "{name}:fetch-mailbox-continued {mbox}",
                                    name = self.name,
                                    mbox = self.mailbox_entries[&mailbox_hash].path
                                )
                                .into(),
                                rest.into_future(),
                                self.is_async(),
                            );
                            self.insert_job(
                                handle.job_id,
                                JobRequest::Fetch {
                                    mailbox_hash,
                                    handle,
                                },
                            );
                            let envelopes = payload
                                .into_iter()
                                .map(|e| (e.hash(), e))
                                .collect::<HashMap<EnvelopeHash, Envelope>>();
                            let len = envelopes.len();
                            if let Some(updated_mailboxes) = self.collection.merge(
                                envelopes,
                                mailbox_hash,
                                self.settings.sent_mailbox,
                            ) {
                                for f in updated_mailboxes {
                                    self.main_loop_handler.send(ThreadEvent::UIEvent(
                                        UIEvent::MailboxUpdate((self.hash, f)),
                                    ));
                                }
                            }
                            self.mailbox_entries
                                .entry(mailbox_hash)
                                .and_modify(|entry| {
                                    let prev_len =
                                        if let MailboxStatus::Parsing(prev_len, _) = entry.status {
                                            prev_len
                                        } else {
                                            0
                                        };
                                    entry.status = MailboxStatus::Parsing(prev_len + len, 0);
                                });
                            self.main_loop_handler.send(ThreadEvent::UIEvent(
                                UIEvent::MailboxUpdate((self.hash, mailbox_hash)),
                            ));
                        }
                    }
                }
                JobRequest::IsOnline { ref mut handle, .. } => {
                    self.main_loop_handler.send(ThreadEvent::UIEvent(
                        UIEvent::AccountStatusChange(self.hash, None),
                    ));
                    match handle
                        .try_recv()
                        .map_err(Into::into)
                        .and_then(|inner| inner)
                    {
                        Ok(()) => {
                            let was_disconnected =
                                matches!(self.is_online, IsOnline::Err { .. } | IsOnline::Uninit);
                            self.is_online = IsOnline::True;
                            if was_disconnected {
                                self.watch(None);
                                self.init_account_contacts();
                            }
                            return true;
                        }
                        Err(value) => {
                            self.main_loop_handler
                                .job_executor
                                .set_job_success(job_id, false);
                            self.is_online.set_err(value);
                        }
                    }
                    if matches!(self.is_online, IsOnline::Err { ref value, ..} if !value.is_recoverable())
                    {
                        return true;
                    }
                    _ = self.is_online(false);
                }
                JobRequest::Refresh { ref mut handle, .. } => {
                    try_handle! {
                        handle,
                        Err(err) => {
                            self.main_loop_handler
                                .job_executor
                                .set_job_success(job_id, false);
                            self.is_online.set_err(err);
                            _ = self.is_online(false);
                            self.main_loop_handler.send(ThreadEvent::UIEvent(
                                UIEvent::AccountStatusChange(self.hash, None),
                            ));
                        },
                        () => {
                            let was_disconnected =
                                matches!(self.is_online, IsOnline::Err { .. } | IsOnline::Uninit);
                            self.is_online = IsOnline::True;
                            if was_disconnected {
                                self.watch(None);
                                self.init_account_contacts();
                            }
                            self.main_loop_handler.send(ThreadEvent::UIEvent(
                                UIEvent::AccountStatusChange(self.hash, None),
                            ));
                        }
                    }
                }
                JobRequest::SetFlags {
                    ref mut handle,
                    ref env_hashes,
                    ref mailbox_hash,
                    ref flags,
                } => {
                    try_handle! {
                        handle,
                        Err(err) => {
                            self.main_loop_handler
                                .job_executor
                                .set_job_success(job_id, false);
                            self.main_loop_handler.send(ThreadEvent::UIEvent(
                                UIEvent::Notification {
                                    title:
                                        format!("{}: could not set flag", self.name).into(),

                                    body: None,
                                    kind: NotificationType::Error(err.kind),
                                    source: Some(err),
                                },
                            ));
                        },
                        () => {
                            for env_hash in env_hashes.iter() {
                                if !self.collection.contains_key(&env_hash) {
                                    continue;
                                }
                                let mut env_lck = self.collection.envelopes.write().unwrap();
                                env_lck.entry(env_hash).and_modify(|entry| {
                                    for op in flags.iter() {
                                        match op {
                                            FlagOp::Set(f) => {
                                                let mut flags = entry.flags();
                                                flags.set(*f, true);
                                                entry.set_flags(flags);
                                            }
                                            FlagOp::UnSet(f) => {
                                                let mut flags = entry.flags();
                                                flags.set(*f, false);
                                                entry.set_flags(flags);
                                            }
                                            FlagOp::SetTag(t) => {
                                                entry
                                                    .tags_mut()
                                                    .insert(TagHash::from_bytes(t.as_bytes()));
                                            }
                                            FlagOp::UnSetTag(t) => {
                                                entry.tags_mut().shift_remove(
                                                    &TagHash::from_bytes(t.as_bytes()),
                                                );
                                            }
                                        }
                                    }
                                });
                                #[cfg(feature = "sqlite3")]
                                if let Some(env) = env_lck.get(&env_hash).cloned() {
                                    drop(env_lck);
                                    self.update_cached_env(env, None);
                                }
                            }
                            for env_hash in env_hashes.iter() {
                                self.collection.update_flags(env_hash, *mailbox_hash);
                                self.main_loop_handler
                                    .send(ThreadEvent::UIEvent(UIEvent::EnvelopeUpdate(env_hash)));
                            }
                        }
                    }
                }
                JobRequest::SaveMessage {
                    ref mut handle,
                    ref bytes,
                    ..
                } => {
                    try_handle! {
                        handle,
                        Err(err) => {
                            self.main_loop_handler
                                .job_executor
                                .set_job_success(job_id, false);
                            log::error!("Could not save message: {err}");
                            match File::create_temp_file(
                                bytes,
                                None,
                                None,
                                Some("eml"),
                                false,
                            ) {
                                Ok(file) => {
                                    log::debug!("message saved in {}", file.path().display());
                                    log::info!(
                                        "Message was stored in {} so that you can restore it manually",
                                        file.path().display()
                                    );
                                    self.main_loop_handler.send(ThreadEvent::UIEvent(
                                        UIEvent::Notification {
                                            title: format!("{}: could not save message", self.name).into(),
                                            body: Some(format!(
                                                    "Message was stored in {} so that you can restore it manually",
                                                    file.path().display()
                                            ).into()),
                                            kind: NotificationType::Error(err.kind),
                                            source: Some(err),
                                        },
                                    ));
                                }
                                Err(err) => log::error!("Could not save message: {err}"),
                            }
                        },
                        () => {}
                    }
                }
                JobRequest::SendMessage => {}
                JobRequest::SendMessageBackground { ref mut handle, .. } => {
                    try_handle! {
                        handle,
                        Err(err) => {
                            self.main_loop_handler
                                .job_executor
                                .set_job_success(job_id, false);
                            self.main_loop_handler
                                .send(ThreadEvent::UIEvent(UIEvent::Notification {
                                    title: "Could not send message".into(),
                                    body: None,
                                    kind: NotificationType::Error(err.kind),
                                    source: Some(err),
                                }));
                        },
                        () => {}
                    }
                }
                JobRequest::DeleteMessages { ref mut handle, .. } => {
                    try_handle! {
                        handle,
                        Err(err) => {
                        self.main_loop_handler
                            .job_executor
                            .set_job_success(job_id, false);
                        self.main_loop_handler
                            .send(ThreadEvent::UIEvent(UIEvent::Notification {
                                title:
                                    format!("{}: could not delete message", self.name).into(),
                                body: None,
                                kind: NotificationType::Error(err.kind),
                                    source: Some(err),
                            }));
                        },
                        () => {}
                    }
                }
                JobRequest::Watch { ref mut handle } => {
                    log::trace!("JobRequest::Watch event");
                    is_canceled! { handle };
                    match handle.chan.try_recv() {
                        Err(_) => {
                            /* canceled */
                            self.watch(None);
                        }
                        Ok(Some((None, _))) | Ok(None) => {
                            log::trace!("JobRequest::Watch stream returned None");
                            _ = self.is_online(false);
                            self.watch(None);
                        }
                        Ok(Some((Some(ev), rest))) => {
                            let handle = self.main_loop_handler.job_executor.spawn(
                                format!("{name}:watch", name = self.name).into(),
                                rest.into_future(),
                                self.is_async(),
                            );
                            self.active_jobs
                                .insert(handle.job_id, JobRequest::Watch { handle });
                            match ev {
                                Err(err) => {
                                    log::trace!("JobRequest::Watch error {}", err);
                                    if err.kind.is_timeout()
                                        || matches!(
                                            err.kind,
                                            ErrorKind::Network(NetworkErrorKind::HostLookupFailed)
                                        )
                                        || err.is_recoverable()
                                    {
                                        _ = self.is_online(false);
                                    } else {
                                        self.main_loop_handler
                                            .job_executor
                                            .set_job_success(job_id, false);
                                        // [ref:TODO]: relaunch watch job with ratelimit for failure
                                        self.main_loop_handler.send(ThreadEvent::UIEvent(
                                            UIEvent::Notification {
                                                title: format!(
                                                    "{}: watch thread failed",
                                                    self.name
                                                )
                                                .into(),
                                                body: None,
                                                kind: NotificationType::Error(err.kind),
                                                source: Some(err),
                                            },
                                        ));
                                    }
                                }
                                Ok(ev) => {
                                    self.main_loop_handler.send(ThreadEvent::UIEvent(
                                        UIEvent::BackendEvent(self.hash, ev),
                                    ));
                                }
                            }
                        }
                    }
                }
                JobRequest::Generic {
                    ref name,
                    ref mut handle,
                    ref mut on_finish,
                    log_level,
                } => {
                    is_canceled! { handle };
                    match handle.chan.try_recv() {
                        Ok(Some(Err(err))) => {
                            self.main_loop_handler
                                .job_executor
                                .set_job_success(job_id, false);
                            self.main_loop_handler.send(ThreadEvent::UIEvent(
                                UIEvent::Notification {
                                    title: format!("{}: {name} failed", self.name).into(),
                                    body: None,
                                    kind: NotificationType::Error(err.kind),
                                    source: Some(err),
                                },
                            ));
                        }
                        Ok(Some(Ok(()))) if on_finish.is_none() => {
                            if log_level <= LogLevel::INFO {
                                self.main_loop_handler.send(ThreadEvent::UIEvent(
                                    UIEvent::Notification {
                                        title: format!("{}: {name} succeeded", self.name).into(),
                                        body: None,
                                        kind: NotificationType::Info,
                                        source: None,
                                    },
                                ));
                            }
                        }
                        Err(_) => { /* canceled */ }
                        Ok(Some(Ok(()))) | Ok(None) => {}
                    }
                    if on_finish.is_some() {
                        self.main_loop_handler
                            .send(ThreadEvent::UIEvent(UIEvent::Callback(
                                on_finish.take().unwrap(),
                            )));
                    }
                }
                JobRequest::Contacts(job) => {
                    self.process_contact_event(job_id, job);
                }
            }
            true
        } else {
            false
        }
    }

    pub fn insert_job(&mut self, job_id: JobId, job: JobRequest) {
        self.active_jobs.insert(job_id, job);
        self.active_job_instants.insert(Instant::now(), job_id);
        self.main_loop_handler
            .send(ThreadEvent::UIEvent(UIEvent::StatusEvent(
                StatusEvent::NewJob(job_id),
            )));
    }

    pub fn cancel_job(&mut self, job_id: JobId) -> Option<JobRequest> {
        if let Some(req) = self.active_jobs.remove(&job_id) {
            self.main_loop_handler
                .send(ThreadEvent::UIEvent(UIEvent::StatusEvent(
                    StatusEvent::JobCanceled(job_id),
                )));
            Some(req)
        } else {
            None
        }
    }

    #[inline]
    pub fn is_async(&self) -> IsAsync {
        if self.backend_capabilities.is_async {
            IsAsync::Async
        } else {
            IsAsync::Blocking
        }
    }

    pub fn signature_file(&self) -> Option<PathBuf> {
        xdg::BaseDirectories::with_profile("meli", self.name.as_ref())
            .ok()
            .and_then(|d| {
                d.place_config_file("signature")
                    .ok()
                    .filter(|p| p.is_file())
            })
            .or_else(|| {
                xdg::BaseDirectories::with_prefix("meli")
                    .ok()
                    .and_then(|d| {
                        d.place_config_file("signature")
                            .ok()
                            .filter(|p| p.is_file())
                    })
            })
            .or_else(|| {
                xdg::BaseDirectories::new().ok().and_then(|d| {
                    d.place_config_file("signature")
                        .ok()
                        .filter(|p| p.is_file())
                })
            })
            .or_else(|| Some(Path::new("~/.signature").expand()).filter(|p| p.is_file()))
    }
}

impl Index<&MailboxHash> for Account {
    type Output = MailboxEntry;
    fn index(&self, index: &MailboxHash) -> &MailboxEntry {
        &self.mailbox_entries[index]
    }
}

impl IndexMut<&MailboxHash> for Account {
    fn index_mut(&mut self, index: &MailboxHash) -> &mut MailboxEntry {
        self.mailbox_entries.get_mut(index).unwrap()
    }
}
