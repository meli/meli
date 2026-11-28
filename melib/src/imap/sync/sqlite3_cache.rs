//
// melib - IMAP
//
// Copyright 2024 Emmanouil Pitsidianakis <manos@pitsidianak.is>
//
// This file is part of melib.
//
// melib is free software: you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 3 of the License, or
// (at your option) any later version.
//
// melib is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with melib. If not, see <http://www.gnu.org/licenses/>.
//
// SPDX-License-Identifier: EUPL-1.2 OR GPL-3.0-or-later

use std::{
    collections::{BTreeMap, HashMap},
    path::{Path, PathBuf},
    sync::Arc,
};

use imap_types::sequence::ONE;

use crate::{
    backends::{EnvelopeHashBatch, FlagOp, MailboxHash, RefreshEvent, RefreshEventKind, TagHash},
    email::{Envelope, EnvelopeHash},
    error::{Error, ErrorKind, Result, ResultIntoError as _},
    imap::{
        sync::cache::{CachedEnvelope, CachedState, ImapCache, ImapCacheReset},
        ModSequence, SelectResponse, UIDStore, UID, UIDVALIDITY,
    },
    utils::sqlite3::{
        self,
        rusqlite::types::{FromSql, FromSqlError, FromSqlResult, ToSql, ToSqlOutput, Value},
        Connection, DatabaseDescription,
    },
};

#[derive(Debug)]
pub struct Sqlite3Cache {
    connection: Connection,
    loaded_mailboxes: BTreeMap<MailboxHash, CachedState>,
    uid_store: Arc<UIDStore>,
    data_dir: Option<PathBuf>,
}

const DB_DESCRIPTION: DatabaseDescription = DatabaseDescription {
    name: "header_cache.db",
    identifier: None,
    application_prefix: "meli",
    directory: None,
    init_script: Some(
        "PRAGMA foreign_keys = true;
    PRAGMA encoding = 'UTF-8';

    CREATE TABLE IF NOT EXISTS envelopes (
                    hash             INTEGER NOT NULL,
                    mailbox_hash     INTEGER NOT NULL,
                    uid              INTEGER NOT NULL,
                    modsequence      INTEGER,
                    envelope         BLOB NOT NULL,
                    PRIMARY KEY (mailbox_hash, uid),
                    FOREIGN KEY (mailbox_hash) REFERENCES mailbox(mailbox_hash) ON DELETE CASCADE
                   );
    CREATE TABLE IF NOT EXISTS mailbox (
                mailbox_hash     INTEGER UNIQUE,
                uidvalidity      INTEGER,
                max_uid          INTEGER,
                flags            BLOB NOT NULL,
                highestmodseq    INTEGER,
                PRIMARY KEY (mailbox_hash)
               );
    CREATE INDEX IF NOT EXISTS envelope_uid_idx ON envelopes(mailbox_hash, uid ASC);
    CREATE INDEX IF NOT EXISTS envelope_idx ON envelopes(hash);
    CREATE INDEX IF NOT EXISTS mailbox_idx ON mailbox(mailbox_hash);",
    ),
    version: 5,
};

impl From<EnvelopeHash> for Value {
    fn from(env_hash: EnvelopeHash) -> Self {
        (env_hash.0 as i64).into()
    }
}

impl ToSql for ModSequence {
    fn to_sql(&self) -> rusqlite::Result<ToSqlOutput<'_>> {
        Ok(ToSqlOutput::from(self.0.get() as i64))
    }
}

impl FromSql for ModSequence {
    fn column_result(value: rusqlite::types::ValueRef) -> FromSqlResult<Self> {
        let i: i64 = FromSql::column_result(value)?;
        if i == 0 {
            return Err(FromSqlError::OutOfRange(0));
        }
        Ok(Self::try_from(i).unwrap())
    }
}

impl Sqlite3Cache {
    pub fn get(uid_store: Arc<UIDStore>, data_dir: Option<&Path>) -> Result<Self> {
        let data_dir = data_dir.map(|p| p.to_path_buf());
        let db_desc = DatabaseDescription {
            identifier: Some(uid_store.account_name.to_string().into()),
            directory: data_dir.clone().map(|p| p.into()),
            ..DB_DESCRIPTION.clone()
        };
        let connection = match db_desc.open_or_create_db() {
            Ok(c) => Ok(c),
            Err(err) => {
                // try resetting database on error, but only one time.
                if db_desc.reset_db().is_ok() {
                    db_desc.open_or_create_db()
                } else {
                    Err(err)
                }
            }
        }?;

        Ok(Self {
            connection,
            loaded_mailboxes: BTreeMap::default(),
            uid_store,
            data_dir,
        })
    }

    pub fn cached_states(&mut self) -> Result<HashMap<MailboxHash, CachedState>> {
        let tx = self.connection.transaction()?;
        let mut stmt = tx.prepare("SELECT mailbox_hash FROM mailbox;")?;

        let hashes = stmt
            .query_map(sqlite3::params![], |row| row.get(0))?
            .collect::<std::result::Result<Vec<MailboxHash>, _>>()?;
        drop(stmt);
        drop(tx);
        let mut ret = HashMap::default();
        for hash in hashes {
            if let Some(state) = self.mailbox_state(hash)? {
                ret.insert(hash, state);
            }
        }
        Ok(ret)
    }
}

impl ImapCacheReset for Sqlite3Cache {
    fn reset_db(uid_store: &UIDStore, data_dir: Option<&Path>) -> Result<()> {
        let db_desc = DatabaseDescription {
            identifier: Some(uid_store.account_name.to_string().into()),
            directory: data_dir.map(|p| p.to_path_buf().into()),
            ..DB_DESCRIPTION.clone()
        };
        db_desc.reset_db()
    }
}

impl ImapCache for Sqlite3Cache {
    fn reset(&mut self) -> Result<()> {
        Self::reset_db(&self.uid_store, self.data_dir.as_deref())
    }

    fn lastseenuid(&mut self, mailbox_hash: MailboxHash) -> Result<Option<UID>> {
        let tx = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let env_lastseenuid: Option<UID> = {
            let mut stmt = tx.prepare("SELECT MAX(uid) FROM envelopes WHERE mailbox_hash = ?1;")?;

            let ret = stmt.query_row(sqlite3::params![mailbox_hash], |row| row.get(0))?;
            drop(stmt);
            ret
        };
        let mut lastseenuid = {
            let mut stmt = tx.prepare("SELECT max_uid FROM mailbox WHERE mailbox_hash = ?1;")?;

            let ret = stmt.query_row(sqlite3::params![mailbox_hash], |row| {
                row.get(0).map(|i: Option<u32>| i.and_then(UID::new))
            })?;
            drop(stmt);
            ret
        };
        if lastseenuid != env_lastseenuid {
            lastseenuid = env_lastseenuid;
            tx.execute(
                "UPDATE mailbox SET max_uid=?1 where mailbox_hash = ?2;",
                sqlite3::params![env_lastseenuid.map(UID::get).unwrap_or(0), mailbox_hash],
            )?;
            tx.commit()?;
        }
        if let Some(lastseenuid) = lastseenuid {
            self.uid_store
                .lastseenuid
                .lock()
                .unwrap()
                .insert(mailbox_hash, lastseenuid);
        } else {
            self.uid_store
                .lastseenuid
                .lock()
                .unwrap()
                .remove(&mailbox_hash);
        }
        Ok(lastseenuid)
    }

    fn mailbox_state(&mut self, mailbox_hash: MailboxHash) -> Result<Option<CachedState>> {
        if let Some(s) = self.loaded_mailboxes.get(&mailbox_hash) {
            return Ok(Some(*s));
        }
        let tx = self.connection.transaction()?;
        let mut stmt = tx.prepare(
            "SELECT uidvalidity, max_uid, flags, highestmodseq FROM mailbox WHERE mailbox_hash = \
             ?1;",
        )?;

        let mut ret = stmt.query_map(sqlite3::params![mailbox_hash], |row| {
            Ok((
                row.get(0)?,
                row.get(1).map(|i: Option<u32>| i.and_then(UID::new))?,
                row.get(2)?,
                row.get(3)?,
            ))
        })?;
        let Some(v) = ret.next() else {
            return Ok(None);
        };
        let (uidvalidity, mut lastseenuid, flags, highestmodseq): (
            UIDVALIDITY,
            Option<UID>,
            Vec<u8>,
            Option<i64>,
        ) = v?;
        let env_lastseenuid: Option<UID> = {
            let mut stmt = tx.prepare("SELECT MAX(uid) FROM envelopes WHERE mailbox_hash = ?1;")?;

            let ret: Option<UID> = stmt.query_row(sqlite3::params![mailbox_hash], |row| {
                row.get(0).map(|i: Option<u32>| i.and_then(UID::new))
            })?;
            drop(stmt);
            ret
        };
        let highestmodseq = highestmodseq.map(|val| ModSequence::try_from(val as u64));
        drop(ret);
        drop(stmt);
        if let Some(highestmodseq) = highestmodseq {
            self.uid_store
                .highestmodseqs
                .lock()
                .unwrap()
                .entry(mailbox_hash)
                .and_modify(|entry| *entry = highestmodseq)
                .or_insert_with(|| highestmodseq);
        } else {
            self.uid_store
                .highestmodseqs
                .lock()
                .unwrap()
                .remove(&mailbox_hash);
        };
        self.uid_store
            .uidvalidity
            .lock()
            .unwrap()
            .entry(mailbox_hash)
            .and_modify(|entry| *entry = uidvalidity)
            .or_insert(uidvalidity);
        let mut tag_lck = self.uid_store.collection.tag_index.write().unwrap();
        for f in String::from_utf8_lossy(&flags).split('\0') {
            let hash = TagHash::from_bytes(f.as_bytes());
            tag_lck.entry(hash).or_insert_with(|| f.to_string());
        }
        if lastseenuid != env_lastseenuid {
            lastseenuid = env_lastseenuid;
            tx.execute(
                "UPDATE mailbox SET max_uid=?1 where mailbox_hash = ?2;",
                sqlite3::params![env_lastseenuid.map(UID::get).unwrap_or(0), mailbox_hash],
            )?;
            tx.commit()?;
        }
        let Some(lastseenuid) = lastseenuid else {
            self.uid_store
                .lastseenuid
                .lock()
                .unwrap()
                .remove(&mailbox_hash);
            return Ok(None);
        };
        self.uid_store
            .lastseenuid
            .lock()
            .unwrap()
            .insert(mailbox_hash, lastseenuid);
        let retval = CachedState {
            cached_highestmodseq: highestmodseq,
            cached_uidvalidity: uidvalidity,
            lastseenuid,
        };
        self.loaded_mailboxes.insert(mailbox_hash, retval);
        Ok(Some(retval))
    }

    fn init_mailbox(
        &mut self,
        mailbox_hash: MailboxHash,
        select_response: &SelectResponse,
    ) -> Result<()> {
        self.loaded_mailboxes.remove(&mailbox_hash);
        let Some(uidvalidity) = select_response.uidvalidity else {
            // Server does not support UIDVALIDITY
            return Ok(());
        };
        let tx = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        tx.execute(
            "DELETE FROM mailbox WHERE mailbox_hash = ?1",
            sqlite3::params![mailbox_hash],
        )
        .chain_err_summary(|| {
            format!(
                "Could not clear cache of mailbox {} account {}",
                mailbox_hash, self.uid_store.account_name
            )
        })?;

        tx.execute(
            "INSERT OR IGNORE INTO mailbox (uidvalidity, flags, highestmodseq, mailbox_hash) \
             VALUES (?1, ?2, ?3, ?4)",
            sqlite3::params![
                uidvalidity,
                select_response
                    .flags
                    .1
                    .iter()
                    .map(|s| s.as_str())
                    .collect::<Vec<&str>>()
                    .join("\0")
                    .as_bytes(),
                select_response
                    .highestmodseq
                    .map(|mseq| mseq.map(|nzero| nzero.0.get()).unwrap_or(0) as i64),
                mailbox_hash
            ],
        )
        .chain_err_summary(|| {
            format!(
                "Could not insert uidvalidity {} in header_cache of account {}",
                uidvalidity, self.uid_store.account_name
            )
        })?;
        tx.commit()?;
        if let Some(lastseenuid) = self
            .uid_store
            .lastseenuid
            .lock()
            .unwrap()
            .get(&mailbox_hash)
            .copied()
        {
            let val = CachedState {
                cached_highestmodseq: select_response.highestmodseq,
                cached_uidvalidity: uidvalidity,
                lastseenuid,
            };
            self.loaded_mailboxes.insert(mailbox_hash, val);
        }
        Ok(())
    }

    fn update_mailbox(
        &mut self,
        mailbox_hash: MailboxHash,
        select_response: &SelectResponse,
    ) -> Result<()> {
        let Some(cached_state) = self.mailbox_state(mailbox_hash)? else {
            return Err(Error::new("Mailbox is not in cache").set_kind(ErrorKind::NotFound));
        };

        let Some(uidvalidity) = select_response.uidvalidity else {
            // Server does not support UIDVALIDITY
            return Ok(());
        };
        let tx = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        tx.execute(
            "UPDATE mailbox SET flags = ?1, highestmodseq = ?2, uidvalidity = ?3 where \
             mailbox_hash = ?4;",
            sqlite3::params![
                select_response
                    .flags
                    .1
                    .iter()
                    .map(|s| s.as_str())
                    .collect::<Vec<&str>>()
                    .join("\0")
                    .as_bytes(),
                select_response
                    .highestmodseq
                    .map(|mseq| mseq.map(|nzero| nzero.0.get()).unwrap_or(0) as i64),
                uidvalidity,
                mailbox_hash,
            ],
        )
        .chain_err_summary(|| {
            format!(
                "Could not update mailbox {} in header_cache of account {}",
                mailbox_hash, self.uid_store.account_name
            )
        })?;
        tx.commit()?;
        let val = CachedState {
            cached_highestmodseq: select_response.highestmodseq,
            cached_uidvalidity: uidvalidity,
            ..cached_state
        };
        self.loaded_mailboxes.insert(mailbox_hash, val);
        Ok(())
    }

    fn envelopes(
        &mut self,
        mailbox_hash: MailboxHash,
        lastseenuid: UID,
        batch_size: UID,
    ) -> Result<Option<Vec<EnvelopeHash>>> {
        if self.mailbox_state(mailbox_hash)?.is_none() {
            return Ok(None);
        }

        let res = {
            let min = lastseenuid
                .get()
                .saturating_sub(batch_size.get())
                .try_into()
                .unwrap_or(ONE);
            let max = lastseenuid;

            self.connection
                .prepare(
                    "SELECT uid, hash, envelope, modsequence FROM envelopes WHERE mailbox_hash = \
                     ?1 AND uid <= ?2 AND uid >= ?3;",
                )?
                .query_map(sqlite3::params![mailbox_hash, max, min], |row| {
                    Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?))
                })?
                .collect::<std::result::Result<_, _>>()
        };
        let ret: Vec<(UID, EnvelopeHash, Envelope, Option<ModSequence>)> = match res {
            Err(err) if matches!(&err, rusqlite::Error::FromSqlConversionFailure(_, _, _)) => {
                log::error!(
                    "IMAP cache error: could not fetch env cache for {}. Reason: {:?}",
                    self.uid_store.account_name,
                    err
                );
                drop(err);
                self.reset()?;
                return Ok(None);
            }
            Err(err) => return Err(err.into()),
            Ok(v) => v,
        };
        let mut env_lck = self.uid_store.envelopes.lock().unwrap();
        let mut hash_index_lck = self.uid_store.hash_index.lock().unwrap();
        let mut uid_index_lck = self.uid_store.uid_index.lock().unwrap();
        let mut env_hashes = Vec::with_capacity(ret.len());
        for (uid, hash, env, modseq) in ret {
            if hash != env.hash() {
                return Ok(None);
            }
            env_hashes.push(env.hash());
            hash_index_lck.insert(env.hash(), (uid, mailbox_hash));
            uid_index_lck.insert((mailbox_hash, uid), env.hash());
            env_lck.insert(
                env.hash(),
                CachedEnvelope {
                    inner: env,
                    uid,
                    mailbox_hash,
                    modsequence: modseq,
                },
            );
        }
        Ok(Some(env_hashes))
    }

    fn update_flags(
        &mut self,
        env_hashes: EnvelopeHashBatch,
        mailbox_hash: MailboxHash,
        flags: Vec<FlagOp>,
    ) -> Result<()> {
        let Self {
            ref mut connection,
            ref uid_store,
            loaded_mailboxes: _,
            data_dir: _,
        } = self;
        let tx = connection.transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let values = std::rc::Rc::new(env_hashes.iter().map(Value::from).collect::<Vec<Value>>());

        let rows = tx
            .prepare("SELECT uid, envelope FROM envelopes WHERE hash IN rarray(?1);")?
            .query_map([values], |row| Ok((row.get(0)?, row.get(1)?)))?
            .filter_map(|r| r.ok())
            .collect::<Vec<(UID, Envelope)>>();
        let mut stmt =
            tx.prepare("UPDATE envelopes SET envelope = ?1 WHERE mailbox_hash = ?2 AND uid = ?3;")?;
        for (uid, mut env) in rows {
            for op in flags.iter() {
                match op {
                    FlagOp::UnSet(flag) | FlagOp::Set(flag) => {
                        let mut f = env.flags();
                        f.set(*flag, op.as_bool());
                        env.set_flags(f);
                    }
                    FlagOp::UnSetTag(tag) | FlagOp::SetTag(tag) => {
                        let hash = TagHash::from_bytes(tag.as_bytes());
                        if op.as_bool() {
                            env.tags_mut().insert(hash);
                        } else {
                            env.tags_mut().shift_remove(&hash);
                        }
                    }
                }
            }
            stmt.execute(sqlite3::params![&env, mailbox_hash, uid])?;
            uid_store
                .envelopes
                .lock()
                .unwrap()
                .entry(env.hash())
                .and_modify(|entry| {
                    entry.inner = env;
                });
        }
        drop(stmt);
        tx.commit()?;
        if let Ok(Some(new_lastseenuid)) = self.lastseenuid(mailbox_hash) {
            self.uid_store
                .lastseenuid
                .lock()
                .unwrap()
                .insert(mailbox_hash, new_lastseenuid);
        }
        Ok(())
    }

    fn update(
        &mut self,
        mailbox_hash: MailboxHash,
        refresh_events: &[(UID, RefreshEvent)],
    ) -> Result<()> {
        {
            let Self {
                ref mut connection,
                ref uid_store,
                loaded_mailboxes: _,
                data_dir: _,
            } = self;
            let tx =
                connection.transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
            let mut hash_index_lck = uid_store.hash_index.lock().unwrap();
            let mut uid_index_lck = uid_store.uid_index.lock().unwrap();
            for (uid, event) in refresh_events {
                match &event.kind {
                    RefreshEventKind::Remove(env_hash) => {
                        hash_index_lck.remove(env_hash);
                        uid_index_lck.remove(&(mailbox_hash, *uid));
                        uid_store.envelopes.lock().unwrap().remove(env_hash);
                        tx.execute(
                            "DELETE FROM envelopes WHERE mailbox_hash = ?1 AND uid = ?2;",
                            sqlite3::params![mailbox_hash, *uid],
                        )
                        .chain_err_summary(|| {
                            format!(
                                "Could not remove envelope {} uid {} from  mailbox {} account {}",
                                env_hash, *uid, mailbox_hash, uid_store.account_name
                            )
                        })?;
                    }
                    RefreshEventKind::NewFlags(env_hash, (flags, tags)) => {
                        let mut stmt = tx.prepare(
                            "SELECT envelope FROM envelopes WHERE mailbox_hash = ?1 AND uid = ?2;",
                        )?;

                        let mut ret: Vec<Envelope> = stmt
                            .query_map(sqlite3::params![mailbox_hash, *uid], |row| row.get(0))?
                            .collect::<std::result::Result<_, _>>()?;
                        if let Some(mut env) = ret.pop() {
                            env.set_flags(*flags);
                            env.tags_mut().clear();
                            env.tags_mut()
                                .extend(tags.iter().map(|t| TagHash::from_bytes(t.as_bytes())));
                            tx.execute(
                                "UPDATE envelopes SET envelope = ?1 WHERE mailbox_hash = ?2 AND \
                                 uid = ?3;",
                                sqlite3::params![&env, mailbox_hash, *uid],
                            )
                            .chain_err_summary(|| {
                                format!(
                                    "Could not update envelope {} uid {} from  mailbox {} account \
                                     {}",
                                    env_hash, *uid, mailbox_hash, uid_store.account_name
                                )
                            })?;
                            uid_store
                                .envelopes
                                .lock()
                                .unwrap()
                                .entry(*env_hash)
                                .and_modify(|entry| {
                                    entry.inner = env;
                                });
                        }
                    }
                    RefreshEventKind::Update(_, ref env) | RefreshEventKind::Create(ref env) => {
                        use imap_types::fetch::MessageDataItem;

                        let uid = *uid;
                        let modsequence = uid_store
                            .data_items
                            .lock()
                            .unwrap()
                            .get(&(mailbox_hash, uid))
                            .and_then(|items| {
                                items.iter().find_map(|i| {
                                    if let MessageDataItem::ModSeq(m) = i {
                                        Some((*m).into())
                                    } else {
                                        None
                                    }
                                })
                            });
                        hash_index_lck.insert(env.hash(), (uid, mailbox_hash));
                        uid_index_lck.insert((mailbox_hash, uid), env.hash());
                        uid_store.envelopes.lock().unwrap().insert(
                            env.hash(),
                            CachedEnvelope {
                                inner: *(env.clone()),
                                uid,
                                mailbox_hash,
                                modsequence,
                            },
                        );
                        let result = tx.execute(
                            "INSERT OR REPLACE INTO envelopes (hash, uid, mailbox_hash, \
                             modsequence, envelope) VALUES (?1, ?2, ?3, ?4, ?5)",
                            sqlite3::params![env.hash(), uid, mailbox_hash, modsequence, env],
                        );
                        if let Err(err) = result {
                            let summary = format!(
                                "Could not insert envelope {} {} in header_cache of account {}",
                                env.message_id(),
                                env.hash(),
                                uid_store.account_name
                            );
                            if err.sqlite_error_code()
                                == Some(rusqlite::ErrorCode::ConstraintViolation)
                            {
                                // Our only constraint is the mailbox_hash foreign key.
                                return Err(Error::from(err)
                                    .set_summary(summary)
                                    .set_kind(ErrorKind::NotFound));
                            }
                            return Err(Error::from(err).set_summary(summary));
                        }
                    }
                    RefreshEventKind::Rename(old_hash, new_hash) => {
                        use imap_types::fetch::MessageDataItem;

                        let uid = *uid;
                        let modsequence = uid_store
                            .data_items
                            .lock()
                            .unwrap()
                            .get(&(mailbox_hash, uid))
                            .and_then(|items| {
                                items.iter().find_map(|i| {
                                    if let MessageDataItem::ModSeq(m) = i {
                                        Some((*m).into())
                                    } else {
                                        None
                                    }
                                })
                            });
                        hash_index_lck.remove(old_hash);
                        hash_index_lck.insert(*new_hash, (uid, mailbox_hash));
                        uid_index_lck.insert((mailbox_hash, uid), *new_hash);
                        {
                            let mut env_lck = uid_store.envelopes.lock().unwrap();
                            if let Some(cenv) = env_lck.remove(old_hash) {
                                env_lck.insert(
                                    *new_hash,
                                    CachedEnvelope {
                                        inner: cenv.inner,
                                        uid,
                                        mailbox_hash,
                                        modsequence,
                                    },
                                );
                            }
                        }
                        let result = tx.execute(
                            "UPDATE envelopes SET hash = ?1, modsequence = ?2, uid = ?3 WHERE \
                             hash = ?4",
                            sqlite3::params![new_hash, modsequence, uid, old_hash],
                        );
                        if let Err(err) = result {
                            let summary = format!(
                                "Could not update envelope {uid:?} {old_hash:?} in header_cache \
                                 of account {}",
                                uid_store.account_name
                            );
                            if err.sqlite_error_code()
                                == Some(rusqlite::ErrorCode::ConstraintViolation)
                            {
                                // Our only constraint is the mailbox_hash foreign key.
                                return Err(Error::from(err)
                                    .set_summary(summary)
                                    .set_kind(ErrorKind::NotFound));
                            }
                            return Err(Error::from(err).set_summary(summary));
                        }
                    }
                    RefreshEventKind::Rescan
                    | RefreshEventKind::Failure(_)
                    | RefreshEventKind::MailboxCreate(_)
                    | RefreshEventKind::MailboxDelete(_)
                    | RefreshEventKind::MailboxSubscribe(_)
                    | RefreshEventKind::MailboxUnsubscribe(_) => {}
                    RefreshEventKind::MailboxRename {
                        old_mailbox_hash: _,
                        new_mailbox: _,
                    } => {
                        // TODO
                    }
                }
            }
            tx.commit()?;
        }
        if let Ok(Some(new_lastseenuid)) = self.lastseenuid(mailbox_hash) {
            self.uid_store
                .lastseenuid
                .lock()
                .unwrap()
                .insert(mailbox_hash, new_lastseenuid);
        }
        Ok(())
    }

    fn find_envelope(
        &mut self,
        identifier: std::result::Result<UID, EnvelopeHash>,
        mailbox_hash: MailboxHash,
    ) -> Result<Option<CachedEnvelope>> {
        let mut ret: Vec<(UID, Envelope, Option<ModSequence>)> = match identifier {
            Ok(uid) => self
                .connection
                .prepare(
                    "SELECT uid, envelope, modsequence FROM envelopes WHERE mailbox_hash = ?1 AND \
                     uid = ?2;",
                )?
                .query_map(sqlite3::params![mailbox_hash, uid], |row| {
                    Ok((row.get(0)?, row.get(1)?, row.get(2)?))
                })?
                .collect::<std::result::Result<_, _>>()?,
            Err(env_hash) => self
                .connection
                .prepare(
                    "SELECT uid, envelope, modsequence FROM envelopes WHERE mailbox_hash = ?1 AND \
                     hash = ?2;",
                )?
                .query_map(sqlite3::params![mailbox_hash, env_hash], |row| {
                    Ok((row.get(0)?, row.get(1)?, row.get(2)?))
                })?
                .collect::<std::result::Result<_, _>>()?,
        };
        if ret.len() != 1 {
            return Ok(None);
        }
        let (uid, inner, modsequence) = ret.pop().unwrap();
        Ok(Some(CachedEnvelope {
            inner,
            uid,
            mailbox_hash,
            modsequence,
        }))
    }
}
