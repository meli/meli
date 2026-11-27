/*
 * meli - subcommands.rs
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

use std::{
    io::prelude::*,
    path::{Path, PathBuf},
    process::{Command, Stdio},
};

use crossbeam::channel::{Receiver, Sender};
use melib::{
    email::{parser::BytesExt as _, Flag, Mail},
    error::{Error, ErrorKind, Result, ResultIntoError as _},
    utils::{
        futures::timeout,
        logging::{LogLevel, Logger},
        shellexpand::ShellExpandTrait as _,
    },
};

use crate::{
    args::{MigrationOpt, PathOrStdio, ToolOpt},
    conf::{get_config_file, preprocessing::get_included_configs, FileSettings},
    state::State,
    terminal::Ask,
    types::ThreadEvent,
    version_migrations,
};

pub fn create_config(path: Option<PathOrStdio>) -> Result<()> {
    let config_path = match path {
        Some(PathOrStdio::Stdio) => {
            std::io::stdout().write_all(FileSettings::EXAMPLE_CONFIG.as_bytes())?;
            return Ok(());
        }
        Some(PathOrStdio::Path(path)) => path.expand(),
        None => get_config_file()?,
    };
    if config_path.exists() {
        return Err(Error::new(format!(
            "File `{}` already exists.\nMaybe you meant to specify another path?",
            config_path.display()
        )));
    }
    crate::conf::create_config_file(&config_path)?;
    Ok(())
}

pub fn edit_config() -> Result<()> {
    let editor = std::env::var("EDITOR")
        .or_else(|_| std::env::var("VISUAL"))
        .map_err(|err| {
            format!("Could not find any value in environment variables EDITOR and VISUAL. {err}")
        })?;
    let config_path = get_config_file()?;

    let mut cmd = Command::new(editor);

    let mut handle = &mut cmd;
    for c in get_included_configs(&config_path)? {
        handle = handle.arg(&c);
    }
    let mut handle = handle
        .stdin(Stdio::inherit())
        .stdout(Stdio::inherit())
        .stderr(Stdio::inherit())
        .spawn()?;
    handle.wait()?;
    Ok(())
}

#[cfg(feature = "cli-docs")]
pub fn man(page: crate::manpages::ManPages, source: bool) -> Result<String> {
    page.read(source)
}

#[cfg(feature = "cli-docs")]
#[expect(clippy::print_stdout)]
pub fn pager(v: String, no_raw: bool) -> Result<()> {
    if no_raw || !crate::terminal::is_tty() {
        println!("{v}");
        return Ok(());
    }

    let mut handle = Command::new("sh")
        .arg("-c")
        .arg(std::env::var("PAGER").unwrap_or_else(|_| "more".to_string()))
        .stdin(Stdio::piped())
        .stdout(Stdio::inherit())
        .stderr(Stdio::inherit())
        .spawn()?;
    handle.stdin.take().unwrap().write_all(v.as_bytes())?;
    handle.wait()?;

    Ok(())
}

#[cfg(not(feature = "cli-docs"))]
pub fn man(_: crate::args::ManOpt) -> Result<()> {
    Err(Error::new("error: this version of meli was not build with embedded documentation (cargo feature `cli-docs`). You might have it installed as manpages (eg `man meli`), otherwise check https://meli-email.org"))
}

#[expect(clippy::print_stdout)]
pub fn compiled_with() -> Result<()> {
    #[cfg(feature = "notmuch")]
    println!("notmuch");
    #[cfg(feature = "jmap")]
    println!("jmap");
    #[cfg(feature = "sqlite3")]
    println!("sqlite3");
    #[cfg(feature = "smtp")]
    println!("smtp");
    #[cfg(feature = "dbus-notifications")]
    println!("dbus-notifications");
    #[cfg(feature = "cli-docs")]
    println!("cli-docs");
    #[cfg(feature = "gpgme")]
    println!("gpgme");
    #[cfg(feature = "sequoia")]
    println!("sequoia");
    Ok(())
}

pub fn test_config(path: Option<PathOrStdio>) -> Result<()> {
    let config_path = match path {
        Some(PathOrStdio::Stdio) => {
            let mut input = String::new();
            std::io::stdin().read_to_string(&mut input)?;
            if input.trim().is_empty() {
                return Err(Error::new("Input was empty.").set_kind(ErrorKind::ValueError));
            }
            FileSettings::validate_string(input, false)?;
            return Ok(());
        }
        Some(PathOrStdio::Path(path)) => {
            path.expand().canonicalize().chain_err_related_path(&path)?
        }
        None => get_config_file()?,
    };
    FileSettings::validate(config_path, false)?;
    Ok(())
}

pub fn view(
    path: PathBuf,
    sender: Sender<ThreadEvent>,
    receiver: Receiver<ThreadEvent>,
) -> Result<State> {
    let path = path.expand().canonicalize().chain_err_related_path(&path)?;
    if !matches!(path.try_exists(), Ok(true)) {
        return Err(Error::new(format!(
            "`{}` is not a valid path",
            path.display()
        )));
    } else if !path.is_file() {
        return Err(Error::new(format!("`{}` is a directory", path.display())));
    }
    let bytes = std::fs::read(&path)
        .chain_err_summary(|| format!("Could not read from `{}`", path.display()))?;

    if bytes.starts_with(b"From ") {
        use std::{
            collections::HashMap,
            sync::{Arc, Mutex},
        };

        use melib::{
            conf::AccountSettings,
            email::{Envelope, EnvelopeHash},
            error::Result,
            mbox::MessageIterator,
        };

        let Some(mbox_format) = melib::mbox::MboxFormat::detect(&bytes) else {
            return Err(Error::new("Could not detect mbox format").set_kind(ErrorKind::ValueError));
        };
        let is_crlf = bytes.contains_subsequence(b"\r\n");
        let index: Arc<Mutex<HashMap<EnvelopeHash, _>>> = Arc::new(Mutex::new(HashMap::default()));
        let message_iter = MessageIterator {
            index,
            input: &bytes,
            offset: 0,
            file_offset: 0,
            format: mbox_format,
            is_crlf,
        };
        let envelopes: Vec<Envelope> = message_iter.collect::<Result<Vec<_>>>()?;
        if envelopes.len() == 1 {
            let mut state = State::new(
                Some(crate::conf::Settings::without_accounts().unwrap_or_default()),
                sender,
                receiver,
            )?;
            let main_loop_handler = state.context.main_loop_handler.clone();

            let wrapper = Mail::new(bytes, Some(Flag::SEEN))
                .chain_err_summary(|| format!("Could not parse `{}`", path.display()))?;
            state.register_component(Box::new(crate::mail::view::envelope::EnvelopeView::new(
                wrapper,
                None,
                None,
                None,
                main_loop_handler,
            )));
            return Ok(state);
        }
        let mut settings = crate::conf::Settings::without_accounts().unwrap_or_default();
        let mut ac = AccountSettings {
            name: "mbox".into(),
            root_mailbox: path.display().to_string(),
            format: "mbox".into(),
            read_only: true,
            manual_refresh: true,
            ..AccountSettings::default()
        };
        ac.extra
            .insert("prefer_mbox_type".into(), mbox_format.to_string().into());
        settings.accounts.insert("mbox".into(), ac.into());

        let mut state = State::new(Some(settings), sender, receiver)?;

        let window = Box::new(crate::utilities::Tabbed::new(
            vec![Box::new(crate::mail::listing::Listing::new(
                &mut state.context,
            ))],
            &state.context,
        ));

        state.register_component(Box::new(crate::utilities::StatusBar::new(
            &state.context,
            window,
        )));
        state.register_component(Box::new(crate::notifications::NotificationRouter::new(
            &state.context,
        )));
        return Ok(state);
    }
    let mut state = State::new(
        Some(crate::conf::Settings::without_accounts().unwrap_or_default()),
        sender,
        receiver,
    )?;
    let main_loop_handler = state.context.main_loop_handler.clone();

    let wrapper = Mail::new(bytes, Some(Flag::SEEN))
        .chain_err_summary(|| format!("Could not parse `{}`", path.display()))?;
    state.register_component(Box::new(crate::mail::view::envelope::EnvelopeView::new(
        wrapper,
        None,
        None,
        None,
        main_loop_handler,
    )));
    Ok(state)
}

#[expect(clippy::print_stdout, clippy::print_stderr)]
pub fn tool(path: Option<PathBuf>, opt: ToolOpt) -> Result<()> {
    fn get_account(
        logger: &Logger,
        path: Option<PathBuf>,
        account: &str,
    ) -> Result<(crate::conf::FileAccount, crate::conf::AccountConf)> {
        let config_path = if let Some(path) = path {
            path.expand().canonicalize().chain_err_related_path(&path)?
        } else {
            get_config_file()?
        };
        let conf = FileSettings::validate(config_path, false)?;
        if !conf.accounts.contains_key(&account.to_string()) {
            println!(
                "The configuration file does not contain the account `{account}`. It contains the \
                 following:"
            );
            for a in conf.accounts.keys() {
                println!("{a}");
            }
            return Err("Try again with a valid account name.".into());
        }
        if logger.log_level() != conf.log.maximum_level {
            logger.change_log_level(conf.log.maximum_level)
        }
        let file_account_conf = conf.accounts[account].clone();
        let account_conf: crate::conf::AccountConf = file_account_conf.clone().try_into()?;
        Ok((file_account_conf, account_conf))
    }

    let logger = Logger::new_with(LogLevel::INFO, false);
    match opt {
        #[cfg(feature = "smtp")]
        ToolOpt::SmtpShell { ref account } => {
            use crate::conf::composing::SendMail;

            let (file_account_conf, _) = get_account(&logger, path, account)?;
            let send_mail = file_account_conf.send_mail;
            let SendMail::Smtp(smtp_conf) = send_mail else {
                panic!("smtp shell requires an smtp configuration for account {account}");
            };
            std::thread::spawn(move || {
                let ex = smol::Executor::new();
                futures::executor::block_on(ex.run(futures::future::pending::<()>()));
            });

            let mut conn = futures::executor::block_on(
                melib::smtp::SmtpConnection::new_connection(smtp_conf),
            )?;
            let mut input = String::new();
            let mut res = String::with_capacity(8 * 1024);
            println!(
                "Connected. Type a valid SMTP command such as EHLO and hit Return. Exit with \
                 Ctrl+C or with the command QUIT."
            );
            loop {
                use std::io;
                input.clear();
                res.clear();

                match io::stdin().read_line(&mut input) {
                    Ok(_) => {
                        futures::executor::block_on(timeout(
                            None,
                            conn.send_command(&[input.trim().as_bytes()]),
                        ))
                        .unwrap()
                        .unwrap();
                        futures::executor::block_on(timeout(None, conn.read_lines(&mut res, None)))
                            .unwrap()
                            .unwrap();
                        println!("\rC: {}", input.trim());
                        print!("S: {res}");
                        if input.trim().eq_ignore_ascii_case("quit") {
                            break;
                        }
                    }
                    Err(error) => println!("error: {error}"),
                }
            }
        }
        ToolOpt::ImapShell { ref account } => {
            use melib::imap::{imap_codec::imap_types::command::CommandBody, RequiredResponses};

            let (_, account_conf) = get_account(&logger, path, account)?;
            let imap = melib::imap::ImapType::new(
                &account_conf.account,
                Default::default(),
                melib::backends::BackendEventConsumer::new(std::sync::Arc::new(|_, _| {})),
            )?;

            std::thread::spawn(move || {
                let ex = smol::Executor::new();
                futures::executor::block_on(ex.run(futures::future::pending::<()>()));
            });

            let mut conn = melib::imap::ImapConnection::new(
                imap.server_conf.clone(),
                "ImapType::shell".into(),
                imap.uid_store.clone(),
                true,
            );

            futures::executor::block_on(timeout(imap.server_conf.timeout, conn.connect()))
                .unwrap()
                .unwrap();
            let mut res = Vec::with_capacity(8 * 1024);
            futures::executor::block_on(timeout(
                imap.server_conf.timeout,
                conn.send_command(CommandBody::Noop),
            ))
            .unwrap()
            .unwrap();
            futures::executor::block_on(timeout(
                imap.server_conf.timeout,
                conn.read_response(&mut res, RequiredResponses::empty()),
            ))
            .unwrap()
            .unwrap();

            let mut input = String::new();
            println!(
                "Connected. Type a valid IMAP command such as LIST \"\" \"*\" and CAPABILITY hit \
                 Return. Exit with Ctrl+C or with the command LOGOUT."
            );
            loop {
                use std::io;
                input.clear();
                res.clear();

                match io::stdin().read_line(&mut input) {
                    Ok(_) => {
                        futures::executor::block_on(timeout(
                            imap.server_conf.timeout,
                            conn.send_command_raw(input.as_bytes()),
                        ))
                        .unwrap()
                        .unwrap();
                        futures::executor::block_on(timeout(
                            imap.server_conf.timeout,
                            conn.read_lines(&mut res, None),
                        ))
                        .unwrap()
                        .unwrap();
                        if input.trim().eq_ignore_ascii_case("logout") {
                            break;
                        }
                        println!("\rC: {}", input.trim());
                        print!("S: {}", String::from_utf8_lossy(&res));
                    }
                    Err(error) => println!("error: {error}"),
                }
            }
        }
        ToolOpt::ManagesieveShell { ref account } => {
            use futures::executor::block_on;

            let (_, account_conf) = get_account(&logger, path, account)?;
            let mut conn = melib::imap::managesieve::ManageSieveConnection::new(
                Default::default(),
                account.clone(),
                &account_conf.account,
                melib::backends::BackendEventConsumer::new(std::sync::Arc::new(|_, _| {})),
            )?;

            std::thread::spawn(move || {
                let ex = smol::Executor::new();
                block_on(ex.run(futures::future::pending::<()>()));
            });

            log::info!("connecting");
            block_on(timeout(
                conn.inner.state.server_conf.timeout,
                conn.connect(),
            ))
            .unwrap()
            .unwrap();
            log::info!("connected");
            let mut input = String::new();
            const AVAILABLE_COMMANDS: &[&str] = &[
                "help",
                "logout",
                "listscripts",
                "checkscript",
                "putscript",
                "setactive",
                "getscript",
                "deletescript",
            ];
            const COMMANDS_HELP: &[&str] = &[
                "help",
                "logout",
                "listscripts and whether they are active",
                "paste a script to check for validity without uploading it",
                "upload a script",
                "set a script as active",
                "get a script by its name",
                "delete a script by its name",
            ];
            println!(
                "managesieve shell: use 'help' for available commands. Use `help <command>` for \
                 help with specific command. Managesieve commands with arguments take them in a \
                 separate line (enter command first, press Enter, then the argument). Exit with \
                 Ctrl+C, Ctrl+D or with the command `logout`."
            );
            enum PrevCmd {
                Checkscript,
                PutscriptName,
                PutscriptString(String),
                SetActiveName,
                GetScriptName,
            }
            use PrevCmd::*;
            let mut prev_cmd: Option<PrevCmd> = None;
            loop {
                use std::io;
                input.clear();
                print!("> ");
                io::stdout().flush().unwrap();

                match io::stdin().read_line(&mut input) {
                    Ok(b) => {
                        let input = input.trim();
                        println!("\rC: {}", input.trim());
                        if b == 0 || input.eq_ignore_ascii_case("logout") {
                            break;
                        }
                        if input.eq_ignore_ascii_case("help") {
                            println!("available commands: [{}]", AVAILABLE_COMMANDS.join(", "));
                            continue;
                        }
                        if input.len() >= "help ".len()
                            && input[0.."help ".len()].eq_ignore_ascii_case("help ")
                        {
                            if let Some(i) = AVAILABLE_COMMANDS
                                .iter()
                                .position(|cmd| cmd.eq_ignore_ascii_case(&input["help ".len()..]))
                            {
                                println!("{}", COMMANDS_HELP[i]);
                            } else {
                                println!("invalid command `{}`", &input["help ".len()..]);
                            }
                            continue;
                        }
                        if input.eq_ignore_ascii_case("listscripts") {
                            match block_on(conn.listscripts()) {
                                Ok(scripts) => {
                                    println!("S: Got {} scripts:", scripts.len());
                                    for (script, active) in scripts {
                                        println!(
                                            "S: - {}active: {}",
                                            if active { "" } else { "in" },
                                            String::from_utf8_lossy(&script)
                                        );
                                    }
                                }
                                Err(err) => {
                                    println!("S: {err}");
                                }
                            }
                        } else if input.eq_ignore_ascii_case("checkscript") {
                            prev_cmd = Some(Checkscript);
                            println!("insert file path of script in new line");
                        } else if input.eq_ignore_ascii_case("putscript") {
                            prev_cmd = Some(PutscriptName);
                            println!("Insert script name in new line");
                        } else if input.eq_ignore_ascii_case("setactive") {
                            prev_cmd = Some(SetActiveName);
                            println!("Insert script name in new line");
                        } else if input.eq_ignore_ascii_case("getscript") {
                            prev_cmd = Some(GetScriptName);
                            println!("Insert script name in new line");
                        } else if input.eq_ignore_ascii_case("deletescript") {
                            println!("unimplemented `{}`", input);
                        } else if let Some(cmd) = prev_cmd.take() {
                            match cmd {
                                Checkscript => {
                                    match std::fs::read_to_string(input)
                                        .chain_err_related_path(Path::new(input))
                                    {
                                        Ok(content) => {
                                            match block_on(conn.checkscript(content.as_bytes())) {
                                                Ok(()) => {
                                                    println!("S: OK");
                                                }
                                                Err(err) => {
                                                    println!("S: {err}");
                                                }
                                            }
                                        }
                                        Err(err) => {
                                            println!("Could not read file: {err}");
                                        }
                                    }
                                }
                                PutscriptName => {
                                    prev_cmd = Some(PutscriptString(input.to_string()));
                                    println!("insert file path of script");
                                }
                                PutscriptString(name) => {
                                    let content = std::fs::read_to_string(input)
                                        .chain_err_related_path(Path::new(input))
                                        .unwrap();
                                    match block_on(
                                        conn.putscript(name.as_bytes(), content.as_bytes()),
                                    ) {
                                        Ok(()) => {
                                            println!("S: OK");
                                        }
                                        Err(err) => {
                                            println!("S: {err}");
                                        }
                                    }
                                }
                                SetActiveName => match block_on(conn.setactive(input.as_bytes())) {
                                    Ok(()) => {
                                        println!("S: OK");
                                    }
                                    Err(err) => {
                                        println!("S: {err}");
                                    }
                                },
                                GetScriptName => match block_on(conn.getscript(input.as_bytes())) {
                                    Ok(script) => {
                                        println!("{}", String::from_utf8_lossy(&script));
                                    }
                                    Err(err) => {
                                        println!("S: {err}");
                                    }
                                },
                            }
                        } else {
                            println!("invalid command `{}`", input);
                        }
                        if input.trim().eq_ignore_ascii_case("logout") {
                            break;
                        }
                        io::stdout().flush().unwrap();
                    }
                    Err(error) => println!("error: {error}"),
                }
            }
        }
        #[cfg(feature = "jmap")]
        ToolOpt::JmapShell { ref account } => {
            let _ = get_account(&logger, path, account)?;
            return Err(Error::new("Sorry, no JMAP shell yet.").set_kind(ErrorKind::NotImplemented));
        }
        #[cfg(feature = "http")]
        ToolOpt::PublicInbox(opt) => {
            use std::fs::OpenOptions;

            use melib::{
                email::address::MessageID,
                utils::patch_retrieve::{PatchSource as _, PublicInboxHTTP},
            };

            use crate::args::PublicInboxOpt;

            match opt {
                PublicInboxOpt::Mbox {
                    ref url,
                    ref list,
                    thread,
                    output,
                    message_id,
                } => {
                    let lore = PublicInboxHTTP::new(url.as_str()).unwrap();
                    let msg_id = MessageID::new(message_id);
                    std::thread::spawn(move || {
                        let ex = smol::Executor::new();
                        futures::executor::block_on(ex.run(futures::future::pending::<()>()));
                    });

                    if thread {
                        use std::io::{BufWriter, Write};

                        use melib::{email::address::Address, mbox::*};

                        let msgs = futures::executor::block_on(
                            lore.fetch_thread(list.as_str(), msg_id.clone())?,
                        )?;
                        let address = Address::new(None::<&str>, "mboxrd@z".to_string());
                        let (mut file, path): (BufWriter<Box<dyn Write>>, _) = match output {
                            Some(PathOrStdio::Stdio) => {
                                (BufWriter::new(Box::new(std::io::stdout())), None)
                            }
                            Some(PathOrStdio::Path(path)) => {
                                let file = OpenOptions::new()
                                    .read(false)
                                    .write(true)
                                    .create_new(true)
                                    .open(&path)?;
                                (std::io::BufWriter::new(Box::new(file)), Some(path))
                            }
                            None => {
                                let mut path = PathBuf::from("./");
                                path.push(msg_id.as_str());
                                path.set_extension("mbox");
                                let file = OpenOptions::new()
                                    .read(false)
                                    .write(true)
                                    .create_new(true)
                                    .open(&path)?;
                                (std::io::BufWriter::new(Box::new(file)), Some(path))
                            }
                        };
                        let format = MboxFormat::MboxCl2;
                        for m in msgs {
                            format.append(
                                &mut file,
                                &m.bytes,
                                Some(&address),
                                Some(0),
                                Default::default(), // Flags and tags
                                MboxMetadata::None,
                                true,
                                false,
                            )?;
                        }
                        file.flush()?;
                        if let Some(path) = path {
                            println!("Saved to {}", path.display());
                        }
                    } else {
                        let msg = futures::executor::block_on(
                            lore.fetch(list.as_str(), msg_id.clone())?,
                        )?;
                        match output {
                            Some(PathOrStdio::Stdio) => {
                                std::io::stdout().write_all(&msg.bytes)?;
                            }
                            Some(PathOrStdio::Path(path)) => {
                                let mut file = OpenOptions::new()
                                    .read(false)
                                    .write(true)
                                    .create_new(true)
                                    .open(&path)?;
                                file.write_all(&msg.bytes)?;
                                file.flush()?;
                                println!("Saved to {}", path.display());
                            }
                            None => {
                                let mut path = PathBuf::from("./");
                                path.push(msg_id.as_str());
                                path.set_extension("mbox");

                                let mut file = OpenOptions::new()
                                    .read(false)
                                    .write(true)
                                    .create_new(true)
                                    .open(&path)?;
                                file.write_all(&msg.bytes)?;
                                file.flush()?;
                                println!("Saved to {}", path.display());
                            }
                        };
                    }
                }
            }
        }
        ToolOpt::Migration(opt) => {
            let version_map = version_migrations::versions();
            match opt {
                MigrationOpt::List => {
                    for v in version_map.values() {
                        print!("version {}", v.version());
                        let migrations = v.migrations();
                        if migrations.is_empty() {
                            println!(": no migrations");
                        } else {
                            println!();
                            for migr in migrations {
                                println!("{id}: {desc}", id = migr.id(), desc = migr.description());
                            }
                        }
                    }
                }
                MigrationOpt::Apply {
                    dry_run,
                    verbose,
                    migration,
                } => {
                    let Some(m) = version_map
                        .values()
                        .flat_map(|v| v.migrations().into_iter().filter(|m| m.id() == migration))
                        .next()
                    else {
                        return Err(Error::new(format!("Migration {migration:?} not found."))
                            .set_kind(ErrorKind::NotFound));
                    };
                    let config = get_config_file()?;
                    let mut stdout = std::io::stdout();
                    let stdin = std::io::stdin();
                    let ask = Ask::new(m.question());
                    if ask.run(&mut stdout, &mut stdin.lock()) {
                        if let Err(err) = m.perform(&config, dry_run, verbose) {
                            eprintln!("\nCould not perform migration: {err}");
                            return Err(err);
                        }
                        println!("v{}/{} [OK]", m.version(), m.id());
                    }
                }
                MigrationOpt::Revert {
                    dry_run,
                    verbose,
                    migration,
                } => {
                    let Some(m) = version_map
                        .values()
                        .flat_map(|v| v.migrations().into_iter().filter(|m| m.id() == migration))
                        .next()
                    else {
                        return Err(Error::new(format!("Migration {migration:?} not found."))
                            .set_kind(ErrorKind::NotFound));
                    };
                    let config = get_config_file()?;
                    let mut stdout = std::io::stdout();
                    let stdin = std::io::stdin();
                    let ask = Ask::new(m.question());
                    if ask.run(&mut stdout, &mut stdin.lock()) {
                        if let Err(err) = m.revert(&config, dry_run, verbose) {
                            eprintln!("\nCould not revert migration: {err}");
                            return Err(err);
                        }
                        println!("v{}/{} [OK]", m.version(), m.id());
                    }
                }
            }
        }
    }
    Ok(())
}
