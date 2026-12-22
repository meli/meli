/*
 * meli
 *
 * Copyright 2017-2018 Manos Pitsidianakis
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

//! The application's state.
//!
//! The UI crate has an [`Box<dyn
//! Component>`](crate::components::Component)-Component-System design. The
//! system part, is also the application's state, so they're both merged in the
//! [`State`] struct.
//!
//! [`State`] owns all the Components of the UI. In the application's main event
//! loop, input is handed to the state in the form of [`UIEvent`] objects which
//! traverse the component graph. Components decide to handle each input or not.
//!
//! Input is received in the main loop from threads which listen on the stdin
//! for user input, observe folders for file changes etc. The relevant struct is
//! [`ThreadEvent`].

use std::{
    borrow::Cow,
    collections::{BTreeSet, VecDeque},
    os::fd::OwnedFd,
    path::{Path, PathBuf},
    sync::Arc,
    thread,
};

use crossbeam::channel::{unbounded, Receiver, Sender};
use indexmap::{IndexMap, IndexSet};
use melib::{
    backends::{
        AccountHash, BackendEvent, BackendEventConsumer, Backends, MailboxHash, RefreshEvent,
        RefreshEventKind, SpecialUsageMailbox,
    },
    error::{Error, ErrorKind, Result, ResultIntoError as _},
    utils::{datetime, logging::LogLevel, shellexpand::ShellExpandTrait as _},
};
use smallvec::SmallVec;

use crate::{
    accounts::Account,
    command::actions::{AccountAction, Action, TabAction},
    components::{Component, ComponentId, ComponentPath, OverlayComponent},
    conf::{data_types::dotaddressable::DotAddressable as _, Settings},
    jobs::{JobExecutor, JobId, JoinHandle},
    mail::listing::Modifier,
    notifications::DisplayMessageBox,
    terminal::{
        input::{get_events, InputCommand},
        Area, ColorContrast, RgbColor, Screen, Tty,
    },
    types::{
        File, ForkedProcess, NotificationType, ProcessRequest, RateLimit, StatusEvent,
        TerminalEvent, ThreadEvent, UIEvent, UIMode,
    },
    utilities::{Pager, UIConfirmationDialog},
};

struct InputHandler {
    pipe: (OwnedFd, OwnedFd),
    rx: Receiver<InputCommand>,
    tx: Sender<InputCommand>,
    state_tx: Sender<ThreadEvent>,
    control: std::sync::Weak<()>,
}

impl InputHandler {
    fn restore(&mut self) {
        let working = Arc::new(());
        let control = Arc::downgrade(&working);

        /* Clear channel without blocking. switch_to_main_screen() issues a kill when
         * returning from a fork and there's no input thread, so the newly created
         * thread will receive it and die. */
        //let _ = self.rx.try_iter().count();
        let rx = self.rx.clone();
        let pipe = nix::unistd::dup(&self.pipe.0)
            .expect("Fatal: Could not dup() input pipe file descriptor");
        let tx = self.state_tx.clone();
        thread::Builder::new()
            .name("input-thread".to_string())
            .spawn(move || get_events(tx, &rx, &pipe, working))
            .unwrap();
        self.control = control;
    }

    fn kill(&self) {
        let _ = nix::unistd::write(&self.pipe.1, &[1]);
        self.tx.send(InputCommand::Kill).unwrap();
    }

    fn check(&mut self) {
        match self.control.upgrade() {
            Some(_) => {}
            None => {
                log::trace!("restarting input_thread");
                self.restore();
            }
        }
    }
}

#[derive(Clone, Debug)]
pub struct MainLoopHandler {
    pub sender: Sender<ThreadEvent>,
    pub job_executor: Arc<JobExecutor>,
}

impl MainLoopHandler {
    #[inline]
    pub fn send(&self, event: ThreadEvent) {
        if let Err(err) = self.sender.send(event) {
            log::error!("Could not send event to main loop: {}", err);
        }
    }
}

/// A context container for loaded settings, accounts, UI changes, etc.
pub struct Context {
    pub accounts: IndexMap<AccountHash, Account>,
    pub settings: Box<Settings>,

    /// Areas of the screen that must be redrawn in the next render
    pub dirty_areas: VecDeque<Area>,

    /// Events queue that components send back to the state
    pub replies: VecDeque<UIEvent>,
    pub realized: IndexMap<ComponentId, Option<ComponentId>>,
    pub unrealized: IndexSet<ComponentId>,
    pub main_loop_handler: MainLoopHandler,
    pub receiver: Receiver<ThreadEvent>,
    input_thread: InputHandler,
    current_dir: PathBuf,
    /// The `cmd_buf` is a integer buffer that accumulates pressed digit
    /// buttons.
    ///
    /// When a movement command is received, such as "move cursor" down, a
    /// component might choose to multiply that movement with the value in
    /// the buffer.
    ///
    /// Since pushing/popping/clearing operations need to also update the status
    /// buffer on the bottom right, this field is only accessible through
    /// special [`Context`] methods.
    cmd_buf: Option<usize>,
    /// Foreground and Background color, as reported by the terminal.
    color_scheme: Option<(ColorContrast, RgbColor, RgbColor)>,
    /// cursor color, as reported by the terminal.
    cursor_color: Option<RgbColor>,
    /// Children processes
    pub children: IndexMap<Cow<'static, str>, Vec<ForkedProcess>>,
    pub temporary_files: Vec<Arc<File>>,
    pub component_states: IndexMap<String, serde_json::Value>,
}

impl Context {
    pub fn replies(&mut self) -> smallvec::SmallVec<[UIEvent; 8]> {
        self.replies.drain(0..).collect()
    }

    pub fn input_kill(&self) {
        self.input_thread.kill();
    }

    pub fn restore_input(&mut self) {
        self.input_thread.restore();
    }

    pub fn is_online_idx(&mut self, account_pos: usize) -> Result<()> {
        let Self {
            ref mut accounts,
            ref mut replies,
            ..
        } = self;
        let was_online = accounts[account_pos].is_online.is_true();
        let ret = accounts[account_pos].is_online(false);
        if ret.is_ok() && !was_online {
            log::trace!("inserting mailbox hashes:");
            for mailbox_node in accounts[account_pos].list_mailboxes() {
                log::trace!(
                    "hash & mailbox: {:?} {}",
                    mailbox_node.hash,
                    accounts[account_pos][&mailbox_node.hash].name()
                );
            }
            accounts[account_pos].watch(None);

            replies.push_back(UIEvent::AccountStatusChange(
                accounts[account_pos].hash(),
                None,
            ));
        }
        if ret.is_ok() != was_online {
            replies.push_back(UIEvent::AccountStatusChange(
                accounts[account_pos].hash(),
                None,
            ));
        }
        ret
    }

    pub fn is_online(&mut self, account_hash: AccountHash) -> Result<()> {
        let idx = self.accounts.get_index_of(&account_hash).unwrap();
        self.is_online_idx(idx)
    }

    #[cfg(test)]
    pub fn new_mock(temp_dir: &tempfile::TempDir) -> Self {
        use crate::conf::tests::{ConfigFile, IMAP_CONFIG};

        for var in [
            "HOME",
            "XDG_CACHE_HOME",
            "XDG_STATE_HOME",
            "XDG_CONFIG_DIRS",
            "XDG_CONFIG_HOME",
            "XDG_DATA_DIRS",
            "XDG_DATA_HOME",
            "MELI_CONFIG",
        ] {
            std::env::remove_var(var);
        }
        for (var, dir) in [
            ("HOME", temp_dir.path().to_path_buf()),
            ("XDG_CACHE_HOME", temp_dir.path().join(".cache")),
            ("XDG_STATE_HOME", temp_dir.path().join(".local/state")),
            ("XDG_CONFIG_HOME", temp_dir.path().join(".config")),
            ("XDG_DATA_HOME", temp_dir.path().join(".local/share")),
        ] {
            std::fs::create_dir_all(&dir).unwrap_or_else(|err| {
                panic!("Could not create {} path, {}: {}", var, dir.display(), err);
            });
            std::env::set_var(var, &dir);
        }
        let (sender, receiver) =
            crossbeam::channel::bounded(32 * ::std::mem::size_of::<ThreadEvent>());
        let job_executor = Arc::new(JobExecutor::new(sender.clone()));
        let input_thread = unbounded();
        let input_thread_pipe = crate::types::pipe().unwrap();
        let backends = Backends::new();
        let config_file = ConfigFile::new(IMAP_CONFIG, temp_dir).unwrap();
        std::env::set_var("MELI_CONFIG", &config_file.path);
        let settings = Box::new(Settings::new().unwrap());
        let accounts = vec![{
            let name = "test".to_string();
            let mut account_conf = crate::conf::AccountConf::default();
            account_conf.conf.format = "maildir".to_string();
            account_conf.account.format = "maildir".to_string();
            account_conf.account.root_mailbox = temp_dir.path().display().to_string();
            let sender = sender.clone();
            let account_hash = AccountHash::from_bytes(name.as_bytes());
            Account::new(
                account_hash,
                name,
                account_conf,
                &backends,
                MainLoopHandler {
                    job_executor: job_executor.clone(),
                    sender: sender.clone(),
                },
                BackendEventConsumer::new(Arc::new(
                    move |account_hash: AccountHash, ev: BackendEvent| {
                        sender
                            .send(ThreadEvent::UIEvent(UIEvent::BackendEvent(
                                account_hash,
                                ev,
                            )))
                            .unwrap();
                    },
                )),
            )
            .unwrap()
        }];
        let accounts = accounts.into_iter().map(|acc| (acc.hash(), acc)).collect();
        let working = Arc::new(());
        let control = Arc::downgrade(&working);
        Self {
            accounts,
            settings,
            dirty_areas: VecDeque::with_capacity(0),
            replies: VecDeque::with_capacity(0),
            realized: IndexMap::default(),
            unrealized: IndexSet::default(),
            temporary_files: Vec::new(),
            current_dir: std::env::current_dir().unwrap().expand(),
            children: IndexMap::default(),
            cmd_buf: None,
            color_scheme: None,
            cursor_color: None,
            input_thread: InputHandler {
                pipe: input_thread_pipe,
                rx: input_thread.1,
                tx: input_thread.0,
                control,
                state_tx: sender.clone(),
            },
            main_loop_handler: MainLoopHandler {
                job_executor,
                sender,
            },
            receiver,
            component_states: IndexMap::default(),
        }
    }

    #[inline]
    pub fn cmd_buf(&self) -> Option<usize> {
        self.cmd_buf
    }

    #[inline]
    pub fn cmd_buf_push(&mut self, c: char, modifier_command: Option<Modifier>) {
        if !c.is_ascii_digit() {
            return;
        }
        let Some(mut cmd_buf) = self.cmd_buf.unwrap_or(0).checked_mul(10) else {
            return;
        };
        cmd_buf += (c as u32 - '0' as u32) as usize;
        self.replies
            .push_back(UIEvent::StatusEvent(StatusEvent::BufSet(
                if let Some(modf) = modifier_command {
                    format!("{modf} {cmd_buf}")
                } else {
                    cmd_buf.to_string()
                },
            )));
        self.cmd_buf = Some(cmd_buf);
    }

    #[inline]
    pub fn cmd_buf_pop(&mut self, modifier_command: Option<Modifier>) {
        if self.cmd_buf.is_none() {
            return;
        }
        let mut cmd_buf = self.cmd_buf.unwrap_or(0);
        cmd_buf /= 10;
        if cmd_buf == 0 {
            self.cmd_buf = None;
            self.replies
                .push_back(UIEvent::StatusEvent(StatusEvent::BufClear));
            return;
        }
        self.replies
            .push_back(UIEvent::StatusEvent(StatusEvent::BufSet(
                if let Some(modf) = modifier_command {
                    format!("{modf} {cmd_buf}")
                } else {
                    cmd_buf.to_string()
                },
            )));
        self.cmd_buf = Some(cmd_buf);
    }

    #[inline]
    #[must_use]
    pub fn cmd_buf_clear(&mut self) -> Option<usize> {
        if self.cmd_buf.is_some() {
            self.replies
                .push_back(UIEvent::StatusEvent(StatusEvent::BufClear));
        }
        std::mem::take(&mut self.cmd_buf)
    }

    pub fn current_dir(&self) -> &Path {
        &self.current_dir
    }

    pub fn color_scheme(&self) -> Option<(ColorContrast, RgbColor, RgbColor)> {
        self.color_scheme
    }

    pub fn cursor_color(&self) -> Option<RgbColor> {
        self.cursor_color
    }

    pub fn create_temp_file(
        &mut self,
        bytes: &[u8],
        filename: Option<&str>,
        path: Option<&mut PathBuf>,
        extension: Option<&str>,
    ) -> Result<Arc<File>> {
        if let (Some(filename), None) = (filename, &path) {
            if let Some(f) =
                File::reuse_temp_file(&self.temporary_files, bytes, filename, extension)?
            {
                return Ok(f);
            }
        }
        let f = Arc::new(File::create_temp_file(
            bytes, filename, path, extension, true,
        )?);
        self.temporary_files.push(Arc::clone(&f));
        Ok(f)
    }
}

/// A State object to manage and own components and components of the UI.
/// `State` is responsible for managing the terminal and interfacing with
/// `melib`
pub struct State {
    screen: Box<Screen<Tty>>,
    draw_rate_limit: RateLimit,
    child: Option<ForkedProcess>,
    pub mode: UIMode,
    overlay: IndexMap<ComponentId, Box<dyn OverlayComponent>>,
    pub ipc_jobs: IndexMap<JobId, JoinHandle<Result<()>>>,
    components: IndexMap<ComponentId, Box<dyn Component>>,
    component_tree: IndexMap<ComponentId, ComponentPath>,
    pub context: Box<Context>,
    timer: thread::JoinHandle<()>,
    message_box: DisplayMessageBox,
}

impl Drop for State {
    fn drop(&mut self) {
        if let Some(Err(err)) = self.kill_main_child() {
            log::debug!("Failed to kill subprocess: {}", err);
        }
        if let (Some(false), Some(child)) = (self.try_wait_on_main_child(), self.child.as_ref()) {
            log::error!("Main subprocess {:?} is still running on exit!", child);
        }
        let mut other_children = std::mem::take(&mut self.context.children);
        for (id, child, err) in other_children
            .iter_mut()
            .flat_map(|(i, v)| v.iter_mut().map(move |v| (i, v)))
            .filter_map(|(id, child)| {
                if let Err(err) = child.kill() {
                    Some((id, child, err))
                } else {
                    None
                }
            })
        {
            log::error!("Failed to kill subprocess {} ({:?}): {}", id, child, err);
        }
        for (id, child, err) in other_children
            .into_iter()
            .map(|(i, v)| (std::rc::Rc::new(i), v))
            .flat_map(|(i, v)| v.into_iter().map(move |v| (i.clone(), v)))
            .filter_map(|(id, mut child)| {
                if let Err(err) = child.try_wait(&mut None) {
                    Some((id, child, err))
                } else {
                    None
                }
            })
        {
            log::error!(
                "Failed to wait for subprocess {} ({:?}): {}",
                id,
                child,
                err
            );
        }
        if self.context.settings.terminal.store_component_states() {
            _ = xdg::BaseDirectories::with_prefix("meli")
                .ok()
                .and_then(|d| d.place_state_file("component_states.json").ok())
                .and_then(|path| {
                    serde_json::to_writer::<_, IndexMap<String, serde_json::Value>>(
                        std::fs::File::create(path).ok()?,
                        &self.context.component_states,
                    )
                    .ok()
                });
            for acc in self.context.accounts.values() {
                _ = xdg::BaseDirectories::with_profile("meli", acc.name.as_ref())
                    .ok()
                    .and_then(|d| d.place_state_file("component_states.json").ok())
                    .and_then(|path| {
                        serde_json::to_writer::<_, IndexMap<String, serde_json::Value>>(
                            std::fs::File::create(path).ok()?,
                            &acc.component_states,
                        )
                        .ok()
                    });
            }
        }
        // When done, restore the defaults to avoid messing with the terminal.
        self.screen.switch_to_main_screen();
    }
}

impl State {
    pub fn new(
        settings: Option<Settings>,
        sender: Sender<ThreadEvent>,
        receiver: Receiver<ThreadEvent>,
    ) -> Result<Self> {
        let default_panic_hook = std::panic::take_hook();
        std::panic::set_hook(Box::new(move |panic_info| {
            let msg = format!(
                "panic occurred{location}{payload}",
                location = if let Some(location) = panic_info.location() {
                    format!(" in file '{}' at line {}", location.file(), location.line())
                } else {
                    String::new()
                },
                payload = if let Some(s) = panic_info.payload().downcast_ref::<&str>() {
                    format!(": {s:?}")
                } else if let Some(s) = panic_info.payload().downcast_ref::<String>() {
                    format!(": {s:?}")
                } else {
                    String::new()
                }
            );
            log::error!("{msg}");
            default_panic_hook(panic_info);
        }));

        // Create async channel to block the input-thread if we need to fork and stop it
        // from reading stdin, see get_events() for details
        let input_thread = unbounded();
        let input_thread_pipe = crate::types::pipe()?;
        let backends = Backends::new();
        let settings = Box::new(if let Some(settings) = settings {
            settings
        } else {
            Settings::new()?
        });

        let (cols, rows) = Tty::terminal_size().chain_err_summary(|| {
            "Could not determine terminal size. Are you running this on a tty? If yes, do you need \
             permissions for tty ioctls?"
        })?;
        let (cols, rows) = (cols as usize, rows as usize);

        let job_executor = Arc::new(JobExecutor::new(sender.clone()));
        let accounts = {
            settings
                .accounts
                .iter()
                .map(|(n, a_s)| {
                    let sender = sender.clone();
                    let account_hash = AccountHash::from_bytes(n.as_bytes());
                    Account::new(
                        account_hash,
                        n.to_string(),
                        a_s.clone(),
                        &backends,
                        MainLoopHandler {
                            job_executor: job_executor.clone(),
                            sender: sender.clone(),
                        },
                        BackendEventConsumer::new(Arc::new(
                            move |account_hash: AccountHash, ev: BackendEvent| {
                                sender
                                    .send(ThreadEvent::UIEvent(UIEvent::BackendEvent(
                                        account_hash,
                                        ev,
                                    )))
                                    .unwrap();
                            },
                        )),
                    )
                })
                .collect::<Result<Vec<Account>>>()?
        };
        let accounts = accounts.into_iter().map(|acc| (acc.hash(), acc)).collect();

        let timer = {
            let sender = sender.clone();
            thread::Builder::new().spawn(move || {
                let sender = sender;
                loop {
                    thread::park();

                    sender.send(ThreadEvent::Pulse).unwrap();
                    thread::sleep(std::time::Duration::from_millis(100));
                }
            })
        }?;

        timer.thread().unpark();

        let working = Arc::new(());
        let control = Arc::downgrade(&working);
        let mut screen =
            Box::new(Screen::<Tty>::new(Default::default()).with_cols_and_rows(cols, rows));
        screen
            .tty_mut()
            .set_mouse(settings.terminal.use_mouse.is_true())
            .set_draw_fn(if settings.terminal.use_color() {
                Screen::draw_horizontal_segment
            } else {
                Screen::draw_horizontal_segment_no_color
            });
        let message_box = DisplayMessageBox::new(&screen, Arc::clone(&job_executor));
        let component_states = xdg::BaseDirectories::with_prefix("meli")
            .ok()
            .and_then(|d| d.place_state_file("component_states.json").ok())
            .and_then(|path| {
                let file = std::fs::File::open(path).ok()?;
                let reader = std::io::BufReader::new(file);
                serde_json::from_reader::<_, IndexMap<String, serde_json::Value>>(reader).ok()
            })
            .unwrap_or_default();
        let mut s = Self {
            screen,
            child: None,
            mode: UIMode::Normal,
            components: IndexMap::default(),
            overlay: IndexMap::default(),
            component_tree: IndexMap::default(),
            timer,
            draw_rate_limit: RateLimit::new(1, 3, job_executor.clone()),
            message_box,
            context: Box::new(Context {
                accounts,
                settings,
                dirty_areas: VecDeque::with_capacity(5),
                replies: VecDeque::with_capacity(5),
                realized: IndexMap::default(),
                unrealized: IndexSet::default(),
                temporary_files: Vec::new(),
                component_states,
                current_dir: std::env::current_dir()?.expand(),
                children: IndexMap::default(),
                cmd_buf: None,
                color_scheme: None,
                cursor_color: None,
                input_thread: InputHandler {
                    pipe: input_thread_pipe,
                    rx: input_thread.1,
                    tx: input_thread.0,
                    control,
                    state_tx: sender.clone(),
                },
                main_loop_handler: MainLoopHandler {
                    job_executor,
                    sender,
                },
                receiver,
            }),
            ipc_jobs: IndexMap::default(),
        };
        if !s.context.settings.terminal.store_component_states() {
            for acc in s.context.accounts.values_mut() {
                acc.component_states.clear();
            }
        }
        if s.context.settings.terminal.ascii_drawing {
            s.screen.grid_mut().set_ascii_drawing(true);
            s.screen.overlay_grid_mut().set_ascii_drawing(true);
        }
        if s.context.settings.terminal.use_text_presentation() {
            s.screen.grid_mut().set_force_text_presentation(true);
            s.screen
                .overlay_grid_mut()
                .set_force_text_presentation(true);
        }
        if s.context.settings.terminal.draw_hyperlinks() {
            s.screen.grid_mut().set_draw_hyperlinks(true);
            s.screen.overlay_grid_mut().set_draw_hyperlinks(true);
        }

        s.screen.switch_to_alternate_screen(&s.context);
        s.screen.do_tty_queries();
        for i in 0..s.context.accounts.len() {
            if !s.context.accounts[i].backend_capabilities.is_remote {
                s.context.accounts[i].watch(None);
            }
        }
        s.context.restore_input();
        Ok(s)
    }

    /*
     * When we receive a mailbox hash from a watcher thread,
     * we match the hash to the index of the mailbox, request a reload
     * and startup a thread to remind us to poll it every now and then till it's
     * finished.
     */
    pub fn refresh_event(
        &mut self,
        account_hash: AccountHash,
        mailbox_hash: MailboxHash,
        events: Vec<RefreshEventKind>,
    ) {
        if self.context.accounts[&account_hash]
            .mailbox_entries
            .contains_key(&mailbox_hash)
        {
            if self.context.accounts[&account_hash]
                .load(mailbox_hash, false)
                .is_err()
            {
                self.context.accounts[&account_hash]
                    .event_queue
                    .entry(mailbox_hash)
                    .or_default()
                    .extend(events);
                return;
            }
            let Context {
                ref mut accounts, ..
            } = &mut *self.context;

            if let Some(notifications) =
                accounts[&account_hash].consume_refresh_events(events, mailbox_hash)
            {
                for n in notifications {
                    if matches!(n, UIEvent::Notification { .. }) {
                        self.rcv_event(UIEvent::MailboxUpdate((account_hash, mailbox_hash)));
                    }
                    self.rcv_event(n);
                }
            }
        }
    }

    pub fn receiver(&self) -> Receiver<ThreadEvent> {
        self.context.receiver.clone()
    }

    pub fn sender(&self) -> Sender<ThreadEvent> {
        self.context.main_loop_handler.sender.clone()
    }

    pub fn restore_input(&mut self) {
        self.context.restore_input();
    }

    /// On `SIGWINCH` the `State` redraws itself according to the new terminal
    /// size.
    pub fn update_size(&mut self) {
        if self.screen.update_size() {
            self.rcv_event(UIEvent::Resize);
        }
        self.message_box.set_dirty(true);
        self.message_box.initialised = false;

        // Invalidate dirty areas.
        self.context.dirty_areas.clear();
    }

    /// Force a redraw for all dirty components.
    pub fn redraw(&mut self) {
        if !self.draw_rate_limit.tick() {
            return;
        }

        for i in 0..self.components.len() {
            self.draw_component(i);
        }
        let mut areas: smallvec::SmallVec<[Area; 8]> =
            self.context.dirty_areas.drain(0..).collect();

        let can_draw_above_screen: bool = !matches!(self.mode, UIMode::Embedded | UIMode::Fork);
        if self.message_box.active {
            let now = datetime::now();
            if self
                .message_box
                .expiration_start
                .map(|t| t + 5 < now)
                .unwrap_or(false)
            {
                self.message_box.deactivate();
            }
        }

        /* Sort by x_start, ie upper_left corner's x coordinate */
        areas.sort_by(|a, b| a.upper_left().0.partial_cmp(&b.upper_left().0).unwrap());

        if can_draw_above_screen {
            // Check if any dirty area intersects with the area occupied by floating notification box and overlays
            for overlay in self
                .overlay
                .values_mut()
                .map(|c| c as &mut dyn OverlayComponent)
                .chain(
                    self.message_box
                        .active
                        .then_some(&mut self.message_box as &mut dyn OverlayComponent),
                )
            {
                let cached_area = overlay.cached_area();
                if cached_area.generation() != self.screen.generation() {
                    overlay.set_dirty(true);
                } else {
                    let (top, bot) = (cached_area.upper_left(), cached_area.bottom_right());
                    let mut is_dirty = overlay.is_dirty();
                    for a in &areas {
                        let (top_x, top_y) = a.upper_left();
                        let (bottom_x, bottom_y) = a.bottom_right();
                        is_dirty |= !(bottom_y < top.1
                            || bot.1 < top_y
                            || bottom_x < top.0
                            || bot.0 < top_x);
                    }
                    if is_dirty {
                        overlay.set_dirty(is_dirty);
                    }
                }
            }
        }
        self.screen.draw_start();
        /* draw each dirty area */
        let rows = self.screen.area().height();
        for y in 0..rows {
            let mut segment = None;
            for ((x_start, y_start), (x_end, y_end)) in
                areas.iter().map(|a| (a.upper_left(), a.bottom_right()))
            {
                if y < y_start || y > y_end {
                    continue;
                }
                if let Some((x_start, x_end)) = segment.take() {
                    self.screen.draw(x_start..(x_end + 1), y);
                }
                match segment {
                    None => {
                        segment = Some((x_start, x_end));
                    }
                    Some((p_x_start, p_x_end)) if p_x_end < x_start => {
                        self.screen.draw(p_x_start..(p_x_end + 1), y);
                        segment = Some((x_start, x_end));
                    }
                    Some((p_x_start, p_x_end)) if p_x_end < x_end => {
                        self.screen.draw(p_x_start..(p_x_end + 1), y);
                        segment = Some((p_x_end, x_end));
                    }
                    Some((_, ref mut x)) => {
                        *x = x_end;
                    }
                }
            }
            if let Some((x_start, x_end)) = segment {
                self.screen.draw(x_start..(x_end + 1), y);
            }
        }
        areas.clear();

        if can_draw_above_screen {
            if !self.message_box.initialised {
                {
                    let cached_area = self.message_box.cached_area();
                    // Clear area previously occupied by floating notification box
                    if cached_area.generation() == self.screen.area().generation() {
                        for row in self.screen.grid().bounds_iter(cached_area) {
                            self.screen.draw(row.cols(), row.row_index());
                        }
                        let (_, overlay_grid) = self.screen.grid_and_overlay_grid_mut();
                        overlay_grid.clear_area(
                            cached_area,
                            crate::conf::theme_value(&self.context, "theme_default"),
                        );
                    }
                }
            }
            for overlay in self
                .overlay
                .values_mut()
                .map(|c| c as &mut dyn OverlayComponent)
                .chain(
                    self.message_box
                        .active
                        .then_some(&mut self.message_box as &mut dyn OverlayComponent),
                )
            {
                if !overlay.is_dirty() {
                    continue;
                }
                let area: Area = self.screen.area();
                let (_, overlay_grid) = self.screen.grid_and_overlay_grid_mut();
                overlay.draw(overlay_grid, area, &mut self.context);
                let cached_area = overlay.cached_area();
                if cached_area.generation() == area.generation() {
                    for row in self.screen.overlay_grid().bounds_iter(cached_area) {
                        self.screen.draw_overlay(row.cols(), row.row_index());
                    }
                }
            }
        }
        areas.extend(self.context.dirty_areas.drain(..));
        let rows = self.screen.area().height();
        for y in 0..rows {
            let mut segment = None;
            for ((x_start, y_start), (x_end, y_end)) in
                areas.iter().map(|a| (a.upper_left(), a.bottom_right()))
            {
                if y < y_start || y > y_end {
                    continue;
                }
                if let Some((x_start, x_end)) = segment.take() {
                    self.screen.draw_overlay(x_start..(x_end + 1), y);
                }
                match segment {
                    None => {
                        segment = Some((x_start, x_end));
                    }
                    Some((p_x_start, p_x_end)) if p_x_end < x_start => {
                        self.screen.draw_overlay(p_x_start..(p_x_end + 1), y);
                        segment = Some((x_start, x_end));
                    }
                    Some((p_x_start, p_x_end)) if p_x_end < x_end => {
                        self.screen.draw_overlay(p_x_start..(p_x_end + 1), y);
                        segment = Some((p_x_end, x_end));
                    }
                    Some((_, ref mut x)) => {
                        *x = x_end;
                    }
                }
            }
            if let Some((x_start, x_end)) = segment {
                self.screen.draw_overlay(x_start..(x_end + 1), y);
            }
        }
        self.screen.draw_end();
        self.flush();
    }

    /// Draw the entire screen from scratch.
    pub fn render(&mut self) {
        if self.screen.update_size() {
            self.rcv_event(UIEvent::Resize);
        }
        self.context.dirty_areas.push_back(self.screen.area());

        self.redraw();
    }

    pub fn draw_component(&mut self, idx: usize) {
        let component = &mut self.components[idx];

        if component.is_dirty() {
            let area = self.screen.area();
            component.draw(self.screen.grid_mut(), area, &mut self.context);
        }
    }

    pub fn can_quit_cleanly(&mut self) -> bool {
        const QUIT_TITLE: &str = "Quit meli?";

        let Self {
            ref mut components,
            ref context,
            ..
        } = self;
        if !components.values_mut().all(|c| c.can_quit_cleanly(context)) {
            return false;
        }
        if self.context.settings.terminal.quit_confirmation() {
            if !self.overlay.values().any(|c| c.to_string() == QUIT_TITLE) {
                let on_confirm_cb = Box::new({
                    move |_: ComponentId, result: bool, context: &mut Context| {
                        if !result {
                            return;
                        }
                        _ = context.main_loop_handler.sender.send(ThreadEvent::Quit);
                    }
                });
                let value = Box::new(UIConfirmationDialog::new(
                    QUIT_TITLE,
                    vec![(true, "yes".to_string()), (false, "no".to_string())],
                    true,
                    Some(on_confirm_cb),
                    &self.context,
                ));
                debug_assert_eq!(value.to_string(), QUIT_TITLE);
                self.context.replies.push_back(UIEvent::GlobalUIDialog {
                    value,
                    parent: None,
                });
            }
            return false;
        }
        true
    }

    pub fn register_component(&mut self, component: Box<dyn Component>) {
        component.realize(None, &mut self.context);
        self.components.insert(component.id(), component);
    }

    /// Convert user commands to actions/method calls.
    fn exec_command(&mut self, cmd: Action) {
        match cmd {
            Action::SetEnv(key, val) => {
                // SAFETY: we only modify our environment from the main process/thread.
                std::env::set_var(key.as_str(), val.as_str());
            }
            Action::PrintEnv(key) => {
                self.context
                    .replies
                    .push_back(UIEvent::StatusEvent(StatusEvent::UpdateStatus(
                        std::env::var(key.as_str()).unwrap_or_else(|e| e.to_string()),
                    )));
            }
            Action::ChangeCurrentDirectory(dir) => {
                let mut dir = if dir.starts_with('~') {
                    Path::new(&dir).expand_tilde().into_owned()
                } else {
                    Path::new(&dir).to_path_buf()
                };
                if dir.is_relative() {
                    if let Some(parent) = self.context.current_dir.parent() {
                        dir = parent.join(&dir).canonicalize().unwrap_or(dir);
                    } else {
                        dir = dir.canonicalize().unwrap_or(dir);
                    }
                }
                if !matches!(dir.try_exists(), Ok(true)) || !dir.is_dir() {
                    self.context.replies.push_back(UIEvent::Notification {
                        title: "Could not change directory".into(),
                        body: Some(
                            format!(
                                "Directory {} does not exist or is not a directory",
                                dir.display()
                            )
                            .into(),
                        ),
                        kind: NotificationType::Info,
                        source: None,
                    });
                } else if let Err(err) = std::env::set_current_dir(&dir)
                    .map_err(Error::from)
                    .chain_err_related_path(&dir)
                {
                    self.context.replies.push_back(UIEvent::Notification {
                        title: "Could not change directory".into(),
                        body: None,
                        kind: NotificationType::Error(err.kind),
                        source: Some(err),
                    });
                } else {
                    self.context.current_dir = dir;
                    self.context.replies.push_back(UIEvent::StatusEvent(
                        StatusEvent::UpdateStatus(format!(
                            "Changed directory to: {}",
                            self.context.current_dir.display()
                        )),
                    ));
                }
            }
            Action::CurrentDirectory => {
                self.context
                    .replies
                    .push_back(UIEvent::StatusEvent(StatusEvent::UpdateStatus(
                        self.context.current_dir.display().to_string(),
                    )));
            }
            Action::Mailbox(account_name, op) => {
                if let Some(account) = self
                    .context
                    .accounts
                    .values_mut()
                    .find(|a| a.name() == account_name)
                {
                    if let Err(err) = account.mailbox_operation(op) {
                        self.context.replies.push_back(UIEvent::Notification {
                            title: "Could not perform action".into(),
                            body: None,
                            kind: NotificationType::Error(err.kind),
                            source: Some(err),
                        });
                    }
                } else {
                    self.context.replies.push_back(UIEvent::Notification {
                        title: "Could not perform action".into(),
                        body: Some(format!("Account with name `{account_name}` not found").into()),
                        kind: NotificationType::Info,
                        source: None,
                    });
                }
            }
            #[cfg(feature = "sqlite3")]
            Action::AccountAction(ref account_name, AccountAction::ReIndex) => {
                let account_index = if let Some(a) = self
                    .context
                    .accounts
                    .iter()
                    .position(|(_, acc)| acc.name() == account_name)
                {
                    a
                } else {
                    self.context.replies.push_back(UIEvent::Notification {
                        title: "Could not perform action".into(),
                        body: Some(format!("Account {account_name} was not found").into()),
                        kind: NotificationType::Error(ErrorKind::None),
                        source: None,
                    });
                    return;
                };
                if *self.context.accounts[account_index]
                    .settings
                    .conf
                    .search_backend()
                    != crate::conf::data_types::SearchBackend::Sqlite3
                {
                    self.context.replies.push_back(UIEvent::Notification {
                        title: "Could not perform action".into(),
                        body: Some(
                            format!(
                                "Account {account_name} doesn't have an sqlite3 search backend",
                            )
                            .into(),
                        ),
                        kind: NotificationType::Error(ErrorKind::None),
                        source: None,
                    });
                    return;
                }
                let account = &self.context.accounts[account_index];
                let (acc_name, backend_mutex): (Arc<str>, Arc<_>) =
                    (Arc::clone(&account.name), account.backend.clone());
                let job = crate::sqlite3::AccountCache::index(
                    acc_name,
                    account.collection.clone(),
                    backend_mutex,
                );
                let handle = self.context.main_loop_handler.job_executor.spawn(
                    "sqlite3::index".into(),
                    job,
                    crate::sqlite3::AccountCache::is_async(),
                );
                self.context.accounts[account_index].active_jobs.insert(
                    handle.job_id,
                    crate::accounts::JobRequest::Generic {
                        name: "Message index rebuild".into(),
                        handle,
                        on_finish: None,
                        log_level: LogLevel::INFO,
                    },
                );
                self.context.replies.push_back(UIEvent::Notification {
                    title: "Message index rebuild started".into(),
                    body: None,
                    kind: NotificationType::Info,
                    source: None,
                });
            }
            #[cfg(not(feature = "sqlite3"))]
            Action::AccountAction(_, AccountAction::ReIndex) => {
                self.context.replies.push_back(UIEvent::Notification {
                    title: "Message index rebuild failed".into(),
                    body: Some("meli is not built with sqlite3 support".into()),
                    kind: NotificationType::Error(ErrorKind::None),
                    source: None,
                });
            }
            Action::AccountAction(ref account_name, AccountAction::Refresh { ref mailbox }) => {
                let account_index = if let Some(a) = self
                    .context
                    .accounts
                    .iter()
                    .position(|(_, acc)| acc.name() == account_name)
                {
                    a
                } else {
                    self.context.replies.push_back(UIEvent::Notification {
                        title: "Could not perform refresh".into(),
                        body: Some(format!("Account {account_name} was not found").into()),
                        kind: NotificationType::Error(ErrorKind::None),
                        source: None,
                    });
                    return;
                };

                let result = if let Some(mailbox) = mailbox.as_ref() {
                    self.context.accounts[account_index]
                        .mailbox_by_path(mailbox)
                        .and_then(|h| self.context.accounts[account_index].refresh(h))
                } else if let Some(h) = self.context.accounts[account_index]
                    .special_use_mailbox(SpecialUsageMailbox::Inbox)
                {
                    self.context.accounts[account_index].refresh(h)
                } else if let Some(h) = self.context.accounts[account_index]
                    .mailbox_entries
                    .first()
                    .map(|(h, _)| *h)
                {
                    self.context.accounts[account_index].refresh(h)
                } else {
                    Ok(())
                };
                if let Err(err) = result {
                    self.context.replies.push_back(UIEvent::Notification {
                        title: "Could not refresh".into(),
                        body: None,
                        kind: NotificationType::Error(err.kind),
                        source: Some(err),
                    });
                }
            }
            Action::AccountAction(
                ref account_name,
                AccountAction::PrintAccountSetting(ref setting),
            ) => {
                let path = setting.split('.').collect::<SmallVec<[&str; 16]>>();
                if let Some(pos) = self
                    .context
                    .accounts
                    .iter()
                    .position(|(_h, a)| a.name() == account_name)
                {
                    self.context.replies.push_back(UIEvent::StatusEvent(
                        StatusEvent::UpdateStatus(
                            self.context.accounts[pos]
                                .settings
                                .lookup("settings", &path)
                                .unwrap_or_else(|err| err.to_string()),
                        ),
                    ));
                } else {
                    self.context.replies.push_back(UIEvent::Notification {
                        title: "Could not print setting".into(),
                        body: Some(format!("Account {account_name} was not found").into()),
                        kind: NotificationType::Error(ErrorKind::None),
                        source: None,
                    });
                }
            }
            Action::PrintSetting(ref setting) => {
                let path = setting.split('.').collect::<SmallVec<[&str; 16]>>();
                self.context
                    .replies
                    .push_back(UIEvent::StatusEvent(StatusEvent::UpdateStatus(
                        self.context
                            .settings
                            .lookup("settings", &path)
                            .unwrap_or_else(|err| err.to_string()),
                    )));
            }
            Action::ToggleMouse => {
                let new_val = !self.screen.tty().mouse();
                self.screen.tty_mut().set_mouse(new_val);
                self.rcv_event(UIEvent::StatusEvent(StatusEvent::SetMouse(new_val)));
            }
            Action::Quit => {
                if self.can_quit_cleanly() {
                    self.context
                        .main_loop_handler
                        .sender
                        .send(ThreadEvent::Quit)
                        .unwrap();
                }
            }
            #[cfg(feature = "cli-docs")]
            Action::Tab(TabAction::Man(manpage)) => match manpage
                .read(false)
                .map(|text| crate::manpages::ManPages::remove_markup(&text))
            {
                Ok(m) => self.rcv_event(UIEvent::Action(Action::Tab(TabAction::New(Some(
                    Box::new(
                        Pager::from_string(
                            m,
                            &self.context,
                            None,
                            crate::conf::theme_value(&self.context, "theme_default"),
                        )
                        .with_title(manpage.to_string())
                        .with_show_scrollbar(true),
                    ),
                ))))),
                Err(err) => self.context.replies.push_back(UIEvent::Notification {
                    title: "Encountered an error while retrieving manual page.".into(),
                    body: None,
                    kind: NotificationType::Error(ErrorKind::Bug),
                    source: Some(err),
                }),
            },
            Action::Terminal(command) => {
                let process_request = ProcessRequest {
                    owner: None,
                    command: {
                        use std::process::{Command, Stdio};

                        let mut cmd = if let Some(command) = command {
                            let mut cmd = Command::new("sh");
                            cmd.args(["-c", &command]);
                            cmd
                        } else if let Ok(shell) = std::env::var("SHELL") {
                            Command::new(shell)
                        } else {
                            self.context.replies.push_back(UIEvent::Notification {
                                title: "Could not launch terminal".into(),
                                body: Some(
                                    "$SHELL is not set. You can change an envvar's value with \
                                     setenv"
                                        .into(),
                                ),
                                kind: NotificationType::Error(melib::error::ErrorKind::None),
                                source: None,
                            });
                            return;
                        };

                        cmd.stdin(Stdio::inherit())
                            .stdout(Stdio::inherit())
                            .stderr(Stdio::inherit());
                        cmd
                    },
                    spawn: Some(Default::default()),
                    result_cb: Default::default(),
                    temporary_files: vec![],
                }
                .into();
                self.rcv_event(UIEvent::ProcessRequest(process_request));
            }
            Action::SetTheme(themename) => {
                use crate::conf::themes::theme_by_name;
                if theme_by_name(&self.context, &themename).is_some() {
                    let old_settings = self.context.settings.clone();
                    self.context.settings.terminal.theme = themename;
                    self.context
                        .replies
                        .push_back(UIEvent::ConfigReload { old_settings });
                } else {
                    self.context.replies.push_back(UIEvent::Notification {
                        title: "Could not set theme".into(),
                        body: Some(format!("{themename} is not a valid theme name").into()),
                        kind: NotificationType::Error(melib::error::ErrorKind::None),
                        source: None,
                    });
                }
            }
            v => {
                self.rcv_event(UIEvent::Action(v));
            }
        }
    }

    /// The application's main loop sends `UIEvents` to state via this method.
    pub fn rcv_event(&mut self, mut event: UIEvent) {
        if let UIEvent::Input(_) = event {
            if self.message_box.expiration_start.is_none() {
                self.message_box.expiration_start = Some(datetime::now());
            }
        }

        match event {
            // Command type is handled only by State.
            UIEvent::Command(cmd) => {
                match crate::command::parser::parse_command(&cmd) {
                    Ok(action) => {
                        if action.needs_confirmation() {
                            let new = Box::new(UIConfirmationDialog::new(
                                "Are you sure?",
                                vec![(true, "yes".to_string()), (false, "no".to_string())],
                                true,
                                Some(Box::new(
                                    move |id: ComponentId, result: bool, context: &mut Context| {
                                        context.replies.push_back(UIEvent::FinishedUIDialog(
                                            id,
                                            Box::new(if result { Some(action) } else { None }),
                                        ));
                                    },
                                )),
                                &self.context,
                            ));

                            self.overlay.insert(new.id(), new);
                        } else if matches!(action, Action::ReloadConfiguration) {
                            let res = Settings::new().and_then(|new_settings| {
                                let old_accounts = self
                                    .context
                                    .settings
                                    .accounts
                                    .keys()
                                    .collect::<std::collections::HashSet<&String>>();
                                let new_accounts = new_settings
                                    .accounts
                                    .keys()
                                    .collect::<std::collections::HashSet<&String>>();
                                if old_accounts != new_accounts {
                                    return Err("cannot reload account configuration changes; \
                                                restart meli instead."
                                        .into());
                                }
                                for (key, acc) in new_settings.accounts.iter() {
                                    if toml::Value::try_from(acc)
                                        != toml::Value::try_from(
                                            &self.context.settings.accounts[key],
                                        )
                                    {
                                        return Err("cannot reload account configuration \
                                                    changes; restart meli instead."
                                            .into());
                                    }
                                }
                                if toml::Value::try_from(&new_settings)
                                    == toml::Value::try_from(&self.context.settings)
                                {
                                    return Err("No changes detected.".into());
                                }
                                Ok(Box::new(new_settings))
                            });
                            match res {
                                Ok(new_settings) => {
                                    let old_settings =
                                        std::mem::replace(&mut self.context.settings, new_settings);
                                    self.context
                                        .replies
                                        .push_back(UIEvent::ConfigReload { old_settings });
                                    self.context.replies.push_back(UIEvent::Resize);
                                }
                                Err(err) => {
                                    self.context.replies.push_back(UIEvent::Notification {
                                        title: "Could not load configuration".into(),
                                        body: None,
                                        kind: NotificationType::Error(err.kind),
                                        source: Some(err),
                                    });
                                }
                            }
                        } else {
                            self.exec_command(action);
                        }
                    }
                    Err(err) => {
                        self.context.replies.push_back(UIEvent::Notification {
                            title: format!("Invalid command `{cmd}`").into(),
                            body: None,
                            kind: NotificationType::Error(ErrorKind::ValueError),
                            source: Some(err.into()),
                        });
                    }
                }
                return;
            }
            UIEvent::Fork(
                child @ ForkedProcess::Generic {
                    id: _,
                    command: _,
                    child: _,
                },
            ) => {
                let id = child.id().to_string();
                self.context
                    .children
                    .entry(id.into())
                    .or_default()
                    .push(child);
                return;
            }
            UIEvent::Fork(child) => {
                self.mode = UIMode::Fork;
                self.child = Some(child);
                return;
            }
            UIEvent::BackendEvent(
                account_hash,
                BackendEvent::Notice {
                    ref description,
                    ref content,
                    level,
                },
            ) => {
                let msg = format!(
                    "{}: {}{}{}",
                    self.context.accounts[&account_hash].name(),
                    description,
                    if content.is_some() { ": " } else { "" },
                    content.as_deref().unwrap_or("")
                );
                log::log!(level.into(), "{msg}");
                self.show_display_message(msg);
                return;
            }
            UIEvent::BackendEvent(account_hash, BackendEvent::AccountStateChange { message }) => {
                self.rcv_event(UIEvent::AccountStatusChange(account_hash, Some(message)));
                return;
            }
            UIEvent::BackendEvent(
                _,
                BackendEvent::Refresh(RefreshEvent {
                    account_hash,
                    mailbox_hash,
                    kind,
                }),
            ) => {
                self.refresh_event(account_hash, mailbox_hash, vec![kind]);
                return;
            }
            UIEvent::BackendEvent(_, BackendEvent::RefreshBatch(events)) => {
                let mut events_map: IndexMap<(AccountHash, MailboxHash), Vec<RefreshEventKind>> =
                    IndexMap::new();
                for ev in events {
                    events_map
                        .entry((ev.account_hash, ev.mailbox_hash))
                        .or_default()
                        .push(ev.kind);
                }
                for ((account_hash, mailbox_hash), events) in events_map {
                    self.refresh_event(account_hash, mailbox_hash, events);
                }
                return;
            }
            UIEvent::ChangeMode(m) => {
                if matches!(m, UIMode::Normal) {
                    self.screen.grid_mut().cursor = Default::default();
                    self.screen.overlay_grid_mut().cursor = Default::default();
                }

                self.context
                    .main_loop_handler
                    .sender
                    .send(ThreadEvent::UIEvent(UIEvent::ChangeMode(m)))
                    .unwrap();
            }
            UIEvent::Timer(id) if id == self.draw_rate_limit.id() => {
                self.draw_rate_limit.reset();
                self.redraw();
                return;
            }
            UIEvent::Input(ref key)
                if *key == self.context.settings.shortcuts.general.open_terminal =>
            {
                return self.exec_command(Action::Terminal(None));
            }
            ref mut ev @ UIEvent::Notification { .. } => {
                self.message_box.process_event(ev, &mut self.context);
                if self.message_box.is_dirty() {
                    self.redraw();
                }
            }
            UIEvent::FinishedUIDialog(ref id, ref mut results) if self.overlay.contains_key(id) => {
                if let Some(ref mut action @ Some(_)) = results.downcast_mut::<Option<Action>>() {
                    self.exec_command(action.take().unwrap());

                    return;
                }
            }
            UIEvent::Callback(callback_fn) => {
                (callback_fn.0)(&mut self.context);
                return;
            }
            UIEvent::GlobalUIDialog { value, parent } => {
                value.realize(parent, &mut self.context);
                self.overlay.insert(value.id(), value);
                self.process_realizations();
                return;
            }
            UIEvent::ProcessRequest(process_request) => {
                let ProcessRequest {
                    owner,
                    mut command,
                    spawn,
                    result_cb,
                    temporary_files,
                } = *process_request;
                command.current_dir(&self.context.current_dir);
                log::trace!(
                    "Executing: {:?} {:?} in {:?}",
                    command.get_program(),
                    command.get_args().collect::<Vec<_>>(),
                    self.context.current_dir,
                );
                let result_cb = result_cb.unwrap_or_else(|| {
                    let program = command.get_program().to_owned();
                    crate::types::ProcessResultFn(Box::new(move |res| {
                        let Err(err) = res else {
                            return None;
                        };
                        Some(Box::new(UIEvent::Notification {
                            title: format!("Could not execute {program:?}").into(),
                            body: None,
                            kind: NotificationType::Error(err.kind),
                            source: Some(err),
                        }))
                    }))
                });
                let content = if let Some(spawn_fn) = spawn {
                    // Kill input thread so that spawned command can be sole receiver of stdin
                    self.context.input_kill();

                    self.screen.switch_to_main_screen();
                    let result = command.spawn().map_err(Into::into).and_then(|child| {
                        let child = (spawn_fn.0)(child)?;

                        child
                            .wait_with_output()
                            .map_err(Into::into)
                            .and_then(|output| {
                                let status = output.status;
                                if status.success() {
                                    return Ok(output);
                                }
                                Err(Error::new(match status.code() {
                                    Some(code) => {
                                        format!("Process exited with status code: {code}")
                                    }
                                    None => "Process terminated by signal".to_string(),
                                })
                                .set_details(format!("Captured output was: {output:?}")))
                            })
                    });
                    self.screen.switch_to_main_screen();
                    self.screen.switch_to_alternate_screen(&self.context);
                    self.context.restore_input();
                    (result_cb.0)(result)
                } else {
                    (result_cb.0)(command.output().map_err(Into::into).and_then(|output| {
                        let status = output.status;
                        if status.success() {
                            return Ok(output);
                        }
                        Err(Error::new(match status.code() {
                            Some(code) => {
                                format!("Process exited with status code: {code}")
                            }
                            None => "Process terminated by signal".to_string(),
                        })
                        .set_details(format!("Captured output was: {output:?}")))
                    }))
                };
                drop(temporary_files);
                if let Some(content) = content {
                    if content.is::<UIEvent>() {
                        self.rcv_event(*content.downcast::<UIEvent>().unwrap());
                        return;
                    } else if let Some(owner) = owner {
                        self.rcv_event(UIEvent::IntraComm {
                            from: owner,
                            to: owner,
                            content,
                        });
                        return;
                    }
                }
                // No owner, so set ourselves dirty.
                self.render();
                return;
            }
            _ => {}
        }

        self.process_realizations();

        let Self {
            ref mut components,
            ref mut context,
            ref mut overlay,
            ref mut message_box,
            ..
        } = self;

        // inform each component
        let mut handled = message_box.process_event(&mut event, context);
        if !handled {
            for c in overlay.values_mut().map(|o| o as &mut dyn Component) {
                if c.process_event(&mut event, context) || matches!(event, UIEvent::Input(_)) {
                    handled = true;
                    break;
                }
            }
        }

        if !handled {
            for c in components.values_mut() {
                if c.process_event(&mut event, context) {
                    break;
                }
            }
        }

        if !self.context.replies.is_empty() {
            let replies: smallvec::SmallVec<[UIEvent; 8]> =
                self.context.replies.drain(0..).collect();
            // Pass replies to self and call count on the map iterator to force evaluation
            replies.into_iter().map(|r| self.rcv_event(r)).count();
        }
    }

    pub fn rcv_terminal_event(&mut self, event: TerminalEvent) {
        match event {
            TerminalEvent::ColorScheme { fg, bg } => {
                let contrast = RgbColor::compute_scheme_contrast(fg, bg);
                self.screen.set_color_scheme(Some((contrast, fg, bg)));
                self.context.color_scheme = Some((contrast, fg, bg));
                if self.context.settings.terminal.theme.as_str() == crate::conf::themes::AUTO {
                    let old_settings = self.context.settings.clone();
                    match contrast {
                        ColorContrast::Dark => {
                            log::debug!("changing default theme to dark");
                            self.context.settings.terminal.theme =
                                crate::conf::themes::DARK.to_string();
                        }
                        ColorContrast::Light => {
                            log::debug!("changing default theme to light");
                            self.context.settings.terminal.theme =
                                crate::conf::themes::LIGHT.to_string();
                        }
                    }
                    self.context
                        .replies
                        .push_back(UIEvent::ConfigReload { old_settings });
                    self.context.replies.push_back(UIEvent::Resize);
                }
            }
            TerminalEvent::CursorColor { cursor } => {
                self.screen.set_cursor_color(Some(cursor));
                self.context.cursor_color = Some(cursor);
            }
            TerminalEvent::DECModeReport { mode, state } => {
                if mode == 2026 {
                    self.screen
                        .set_dec_mode_2026(state.is_reset() || state.is_set());
                }
            }
        }
    }

    #[inline]
    fn show_display_message(&mut self, msg: String) {
        if self.message_box.try_push(msg, datetime::now()) {
            self.message_box.arm(&mut self.context);
            if self.message_box.is_dirty() {
                self.redraw();
            }
        }
    }

    fn process_realizations(&mut self) {
        while let Some((id, parent)) = self.context.realized.pop() {
            match parent {
                None => {
                    self.component_tree.insert(id, ComponentPath::new(id));
                }
                Some(parent) if self.component_tree.contains_key(&parent) => {
                    let mut v = self.component_tree[&parent].clone();
                    v.push_front(id);
                    if let Some(p) = v.root() {
                        assert_eq!(
                            v.resolve(&self.components[p] as &dyn Component)
                                .unwrap()
                                .id(),
                            id
                        );
                    }
                    self.component_tree.insert(id, v);
                }
                Some(parent) if !self.context.realized.contains_key(&parent) => {
                    log::debug!(
                        "BUG: component_realize new_id = {:?} parent = {:?} but component_tree \
                         does not include parent, skipping.",
                        id,
                        parent
                    );
                    self.component_tree.insert(id, ComponentPath::new(id));
                }
                Some(_) => {
                    let from_index = self.context.realized.len();
                    self.context.realized.insert(id, parent);
                    self.context.realized.move_index(from_index, 0);
                }
            }
        }

        while let Some(id) = self.context.unrealized.pop() {
            let mut to_delete = BTreeSet::new();
            for (desc, _) in self.component_tree.iter().filter(|(_, path)| {
                path.parent()
                    .map(|p| self.context.unrealized.contains(p) || *p == id)
                    .unwrap_or(false)
            }) {
                to_delete.insert(*desc);
            }
            self.context.unrealized.extend(to_delete);
            self.component_tree.shift_remove(&id);
            self.components.shift_remove(&id);
            if let Some(overlay) = self.overlay.shift_remove(&id) {
                let cached_area = overlay.cached_area();
                if cached_area.generation() == self.screen.generation() {
                    self.context.dirty_areas.push_back(cached_area);
                    let (grid, overlay_grid) = self.screen.grid_and_overlay_grid_mut();
                    overlay_grid.copy_area(grid, cached_area, cached_area);
                }
            }
        }
    }

    /// Try wait on `self.child` without blocking.
    ///
    /// Return value is:
    ///
    /// - `None` if there's no child to wait for.
    /// - `Some(true)` if the child has exited.
    /// - `Some(false)` if the child is still running.
    pub fn try_wait_on_main_child(&mut self) -> Option<bool> {
        let child = self.child.as_mut()?;
        let mut event = None;
        let ret = match child.try_wait(&mut event) {
            Ok(false) => Some(false),
            ws @ Ok(true) | ws @ Err(_) => {
                if let Err(err) = ws {
                    if event.is_none() {
                        self.context.replies.push_back(UIEvent::Notification {
                            title: "Could not wait on child process".into(),
                            body: Some(
                                format!(
                                    "{id} pid {pid}: {err}",
                                    id = child.id(),
                                    pid = child.pid()
                                )
                                .into(),
                            ),
                            kind: NotificationType::Error(err.kind),
                            source: Some(err),
                        });
                    }
                }
                self.child = None;
                Some(true)
            }
        };
        if let Some(event) = event {
            self.context.replies.push_back(event);
        }

        ret
    }

    /// Try waiting on `self.child` or `self.context`'s children.
    pub fn try_wait_on_children(&mut self) {
        if !matches!(self.try_wait_on_main_child(), Some(true)) {
            for (id, children) in self.context.children.iter_mut() {
                let mut i = 0;
                while i < children.len() {
                    let mut event = None;
                    match children[i].try_wait(&mut event) {
                        Ok(false) => {
                            i += 1;
                        }
                        ws @ Ok(true) | ws @ Err(_) => {
                            if let Err(err) = ws {
                                log::error!(
                                    "Child {}:{:?} could not be waited for: {}",
                                    id,
                                    children[i],
                                    err
                                );
                            }
                            log::trace!("Child {}:{:?} has exited.", id, children[i]);
                            children.remove(i);
                        }
                    }
                    if let Some(event) = event {
                        self.context.replies.push_back(event);
                    }
                }
            }
            let mut i = 0;
            while i < self.context.children.len() {
                if self.context.children[i].is_empty() {
                    self.context.children.swap_remove_index(i);
                } else {
                    i += 1;
                }
            }
        }
    }

    /// Force kill `self.child`, if it exists.
    ///
    /// Return value is:
    ///
    /// - `None` if there's no child to kill.
    /// - `Some(Ok(()))` if the child is no longer running.
    /// - `Some(Err(_))` if an error occurred.
    pub fn kill_main_child(&mut self) -> Option<Result<()>> {
        Some(self.child.as_mut()?.kill())
    }

    /// Switch back to the terminal's main screen (The command line the user
    /// sees before opening the application)
    pub fn switch_to_main_screen(&mut self) {
        self.screen.switch_to_main_screen();
    }

    pub fn switch_to_alternate_screen(&mut self) {
        self.screen.switch_to_alternate_screen(&self.context);
    }

    fn flush(&mut self) {
        self.screen.flush();
    }

    pub fn check_accounts(&mut self) {
        let mut ctr = 0;
        for i in 0..self.context.accounts.len() {
            if self.context.is_online_idx(i).is_ok() {
                ctr += 1;
            }
        }
        if ctr != self.context.accounts.len() {
            self.timer.thread().unpark();
        }
        self.context.input_thread.check();
    }

    pub fn pulse(&mut self) {
        self.check_accounts();
        self.redraw();
    }
}
