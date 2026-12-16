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

use std::{
    fs::File,
    io::Write as _,
    os::unix::fs::PermissionsExt as _,
    path::Path,
    process::{Command, Stdio},
};

use melib::{
    backends::SpecialUsageMailbox,
    email::{
        compose::Draft,
        headers::HeaderName,
        list_management::{ListAction, ListActions},
        mailto::Mailto,
        Flag,
    },
    error::{Error, Result},
    utils::shellexpand::ShellExpandTrait as _,
    LogLevel,
};

use crate::{
    accounts::JobRequest,
    components::prelude::*,
    mail::compose::{send_draft_async, Composer},
    mailbox_settings,
    types::{ForkedProcess, NotificationType},
};

pub fn save_attachment(path: &Path, bytes: &[u8]) -> Result<()> {
    let mut f = File::options()
        .read(true)
        .write(true)
        .create_new(true)
        .open(path.expand())?;
    let mut permissions = f.metadata()?.permissions();
    permissions.set_mode(0o600); // Read/write for owner only.
    f.set_permissions(permissions)?;
    f.write_all(bytes)?;
    f.flush()?;
    Ok(())
}

/// <https://specifications.freedesktop.org/desktop-entry/latest-single/#exec-variables>
pub fn desktop_exec_to_command(
    command: &str,
    path: String,
    is_url: bool,
) -> Result<(String, Vec<String>)> {
    enum Lexeme<'s> {
        Raw { value: &'s str },
        Quoted { value: &'s str },
    }

    impl<'s> Lexeme<'s> {
        fn unquoted(self) -> Cow<'s, str> {
            const ESCAPED: &[(&str, &str)] =
                &[("\\\"", "\""), ("\\`", "`"), ("\\$", "$"), ("\\\\", "\\")];

            match self {
                Self::Raw { value } => Cow::Borrowed(value),
                Self::Quoted { value } if ESCAPED.iter().all(|(esc, _)| !value.contains(esc)) => {
                    Cow::Borrowed(value)
                }
                Self::Quoted { value } => {
                    let mut value = value.to_string();
                    for (esc, raw) in ESCAPED {
                        if value.contains(esc) {
                            value = value.replace(esc, raw);
                        }
                    }
                    Cow::Owned(value)
                }
            }
        }
    }

    enum State {
        Initial { start: usize },
        Separator,
        InsideQuote { start: usize },
    }

    let mut tokens = vec![];
    let mut state = State::Separator;

    let mut cursor = 0;
    while !command[cursor..].is_empty() {
        if command[cursor..].starts_with('"') {
            match state {
                State::Separator => {
                    state = State::InsideQuote { start: cursor + 1 };
                }
                State::Initial { .. } => {
                    return Err(Error::new("Invalid command: stray double quote character"))
                }
                State::InsideQuote { start } => {
                    tokens.push(Lexeme::Quoted {
                        value: &command[start..cursor],
                    });
                    state = State::Separator;
                }
            }
        } else if command[cursor..].starts_with("\\\"") {
            match state {
                State::Separator | State::Initial { .. } => {
                    return Err(Error::new("Invalid command: stray double quote character"))
                }
                State::InsideQuote { .. } => {
                    cursor += 2;
                }
            }
            continue;
        } else if command[cursor..].starts_with(' ') {
            match state {
                State::Initial { start } => {
                    tokens.push(Lexeme::Raw {
                        value: &command[start..cursor],
                    });
                    state = State::Separator;
                }
                State::Separator => {}
                State::InsideQuote { .. } => {}
            }
        } else if matches!(state, State::Separator) {
            state = State::Initial { start: cursor };
        }
        cursor += 1;
    }
    match state {
        State::Initial { start } => {
            tokens.push(Lexeme::Raw {
                value: &command[start..cursor],
            });
        }
        State::Separator => {}
        State::InsideQuote { .. } => {
            return Err(Error::new("Invalid command: unterminated quotes"))
        }
    }

    let mut output = vec![];
    for token in tokens {
        let value = token.unquoted();
        if value.contains('%') {
            let mut value = value.to_string();
            for deprecated in ["%d", "%D", "%n", "%N", "%v", "%m"] {
                value = value.replace(deprecated, "");
            }
            if value.contains("%f") {
                value = value.replace("%f", &path);
            }
            if value.contains("%F") {
                value = value.replace("%F", &path);
            }
            if value.contains("%u") {
                if is_url {
                    value = value.replace("%u", &path);
                } else {
                    value = value.replace("%u", &format!("file://{path}"));
                }
            }
            if value.contains("%U") {
                if is_url {
                    value = value.replace("%U", &path);
                } else {
                    value = value.replace("%U", &format!("file://{path}"));
                }
            }
            output.push(value);
        } else {
            output.push(value.to_string());
        }
    }
    if output.is_empty() {
        return Err(Error::new("Invalid command: empty"));
    }
    let executable = output.remove(0);

    Ok((executable, output))
}

pub fn handle_mailing_list_action(
    user_action: &MailingListAction,
    available_actions: ListActions,
    coordinates: (AccountHash, MailboxHash, EnvelopeHash),
    context: &mut Context,
) {
    enum ValidOption {
        Email { draft: Draft, auto: bool },
        Url(String),
    }

    let mut valid_options = vec![];
    let mut invalid_options: Vec<Error> = vec![];

    macro_rules! process {
        ($actions:expr) => {{
            for option in $actions {
                match option {
                    ListAction::Email(email) => match Mailto::try_from(email.as_slice()) {
                        Ok(mailto) => {
                            let mut draft: Draft = mailto.into();
                            draft.set_header(
                                HeaderName::FROM,
                                context.accounts[&coordinates.0]
                                    .settings
                                    .account()
                                    .main_identity_address()
                                    .to_string(),
                            );
                            if !matches!(
                                user_action,
                                MailingListAction::ListPost | MailingListAction::ListOwner
                            ) {
                                valid_options.push(ValidOption::Email {
                                    draft: draft.clone(),
                                    auto: true,
                                });
                            }
                            valid_options.push(ValidOption::Email { draft, auto: false });
                        }
                        Err(err) => {
                            invalid_options.push(err);
                        }
                    },
                    ListAction::Url(url) => {
                        valid_options
                            .push(ValidOption::Url(String::from_utf8_lossy(&url).into_owned()));
                    }
                    ListAction::No => {
                        if matches!(user_action, MailingListAction::ListPost) {
                            context.replies.push_back(UIEvent::Notification {
                                title: "Cannot post to list".into(),
                                body: Some(
                                    "List prohibits posting (It has a List-Post: NO header)".into(),
                                ),
                                kind: NotificationType::default(),
                                source: None,
                            });
                            return;
                        }
                        // Ignore invalid "NO" value, it's only for List-Post
                    }
                }
            }
        }};
    }

    let actions = match user_action {
        MailingListAction::ListPost => available_actions.post,
        MailingListAction::ListUnsubscribe => available_actions.unsubscribe,
        MailingListAction::ListArchive => available_actions.archive,
        MailingListAction::ListHelp => available_actions.help,
        MailingListAction::ListSubscribe => available_actions.subscribe,
        MailingListAction::ListOwner => available_actions.owner,
    };
    if let Some(actions) = actions {
        process!(actions);
    }

    if valid_options.is_empty() {
        let title = user_action.as_str().into();
        let body = Some(if invalid_options.is_empty() {
            format!("No {} header found", user_action.as_str()).into()
        } else {
            format!("Could not parse header values: {:?}", invalid_options).into()
        });
        context.replies.push_back(UIEvent::Notification {
            title,
            body,
            kind: NotificationType::default(),
            source: None,
        });
        return;
    }

    let question = format!(
        "{list_id}: {hdr}",
        list_id = available_actions
            .id
            .as_deref()
            .unwrap_or("<list without ID>"),
        hdr = user_action.as_str()
    );
    let options: Vec<(usize, String)> = valid_options
        .iter()
        .enumerate()
        .map(|(i, opt)| {
            (
                i,
                match opt {
                    ValidOption::Email { draft, auto: false } => format!(
                        "Send e-mail to {to} (opens composer tab)",
                        to = &draft.headers[HeaderName::TO]
                    ),
                    ValidOption::Email { draft, auto: true } => format!(
                        "Send e-mail to {to} automatically",
                        to = &draft.headers[HeaderName::TO]
                    ),
                    ValidOption::Url(url) => format!("Open URL {url} with default URL launcher"),
                },
            )
        })
        .collect();
    let user_action_as_str = user_action.as_str();
    let on_confirm_cb = Box::new(
        move |_: ComponentId, results: &[usize], context: &mut Context| {
            let Some(result) = results.first().cloned() else {
                return;
            };
            let opt = valid_options.remove(result);
            match opt {
                ValidOption::Email { draft, auto: false } => {
                    let mut composer = Composer::with_account(coordinates.0, context);
                    composer.set_draft(draft, context);
                    context
                        .replies
                        .push_back(UIEvent::Action(Action::Tab(TabAction::New(Some(
                            Box::new(composer),
                        )))));
                }
                ValidOption::Email { draft, auto: true } => {
                    match send_draft_async(
                        Default::default(),
                        context,
                        coordinates.0,
                        draft,
                        SpecialUsageMailbox::Sent,
                        Flag::SEEN,
                    ) {
                        Err(err) => {
                            context.replies.push_back(UIEvent::Notification {
                                title: format!("Couldn't send {user_action_as_str} e-mail").into(),
                                body: None,
                                kind: NotificationType::Error(err.kind),
                                source: Some(err),
                            });
                        }
                        Ok(fut) => {
                            let account = &mut context.accounts[&coordinates.0];
                            let handle = account.main_loop_handler.job_executor.spawn(
                                user_action_as_str.into(),
                                fut,
                                account.is_async(),
                            );
                            let job_id = handle.job_id;
                            context.accounts[&coordinates.0].insert_job(
                                job_id,
                                JobRequest::Generic {
                                    name: user_action_as_str.into(),
                                    handle,
                                    on_finish: None,
                                    log_level: LogLevel::INFO,
                                },
                            );
                        }
                    }
                }
                ValidOption::Url(url) => {
                    let url_launcher = mailbox_settings!(
                        context[&coordinates.0][&coordinates.1].pager.url_launcher
                    )
                    .as_ref()
                    .map(|s| s.as_str())
                    .unwrap_or(if cfg!(target_os = "macos") {
                        "open"
                    } else {
                        "xdg-open"
                    });
                    match Command::new(url_launcher)
                        .arg(&url)
                        .stdin(Stdio::piped())
                        .stdout(Stdio::piped())
                        .stderr(Stdio::piped())
                        .spawn()
                        .map_err(Error::from)
                    {
                        Ok(child) => {
                            context
                                .children
                                .entry(url_launcher.to_string().into())
                                .or_default()
                                .push(ForkedProcess::Generic {
                                    id: url_launcher.to_string().into(),
                                    command: Some(format!("{url_launcher} {url}").into()),
                                    child,
                                });
                        }
                        Err(err) => {
                            context.replies.push_back(UIEvent::Notification {
                                title: format!("Couldn't launch {url_launcher}").into(),
                                body: None,
                                kind: NotificationType::Error(err.kind),
                                source: Some(err),
                            });
                        }
                    }
                }
            }
        },
    );
    context.replies.push_back(UIEvent::GlobalUIDialog {
        value: Box::new(UIDialog::new(
            question,
            options,
            true,
            Some(on_confirm_cb),
            context,
        )),
        parent: None,
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_desktop_exec() {
        assert_eq!(
            desktop_exec_to_command("ristretto %F", "/tmp/file".to_string(), false).unwrap(),
            ("ristretto".to_string(), vec!["/tmp/file".to_string()]),
        );
        assert_eq!(
            desktop_exec_to_command(
                "/usr/lib/firefox-esr/firefox-esr %u",
                "/tmp/file".to_string(),
                false
            )
            .unwrap(),
            (
                "/usr/lib/firefox-esr/firefox-esr".to_string(),
                vec!["file:///tmp/file".to_string()]
            ),
        );
        assert_eq!(
            desktop_exec_to_command(
                "/usr/lib/firefox-esr/firefox-esr %u",
                "www.example.com".to_string(),
                true
            )
            .unwrap(),
            (
                "/usr/lib/firefox-esr/firefox-esr".to_string(),
                vec!["www.example.com".to_string()]
            ),
        );
        assert_eq!(
            desktop_exec_to_command(
                "/usr/bin/vlc --started-from-file %U",
                "www.example.com".to_string(),
                true
            )
            .unwrap(),
            (
                "/usr/bin/vlc".to_string(),
                vec![
                    "--started-from-file".to_string(),
                    "www.example.com".to_string()
                ]
            ),
        );
        assert_eq!(
            desktop_exec_to_command("zathura --fork %U", "file:///tmp/file".to_string(), true)
                .unwrap(),
            (
                "zathura".to_string(),
                vec!["--fork".to_string(), "file:///tmp/file".to_string()]
            ),
        );
        assert_eq!(
            &desktop_exec_to_command("rist\"restto", "/tmp/file".to_string(), false)
                .unwrap_err()
                .to_string(),
            "Invalid command: stray double quote character"
        );
        assert_eq!(
            &desktop_exec_to_command("rist \\\"restto", "/tmp/file".to_string(), false)
                .unwrap_err()
                .to_string(),
            "Invalid command: stray double quote character"
        );
        assert_eq!(
            &desktop_exec_to_command("\"foo ", "/tmp/file".to_string(), false)
                .unwrap_err()
                .to_string(),
            "Invalid command: unterminated quotes"
        );
        assert_eq!(
            &desktop_exec_to_command("", "/tmp/file".to_string(), false)
                .unwrap_err()
                .to_string(),
            "Invalid command: empty"
        );
    }
}
