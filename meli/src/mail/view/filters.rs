/*
 * meli
 *
 * Copyright 2023 Manos Pitsidianakis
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
    borrow::Cow,
    collections::HashMap,
    io::Write as _,
    process::{Command, Stdio},
};

type ProcessEventFn = fn(&mut ViewFilter, &mut UIEvent, &mut Context) -> bool;

use melib::{
    email::{
        attachment_types::{ContentType, MultipartType, Text},
        attachments::{Attachment, AttachmentBuilder},
        headers::HeaderName,
        parser::BytesExt as _,
    },
    error::{Error, ErrorKind, Result, ResultIntoError as _},
    text::Truncate as _,
    utils::{percent_encoding, xdg::query_default_app},
};
use smallvec::SmallVec;

use crate::{
    components::*,
    jobs::{IsAsync, JobId, JoinHandle},
    mail::view::{utils::desktop_exec_to_command, ViewSettings},
    state::Context,
    terminal::{cells::CellBuffer, Area},
    try_recv_timeout,
    types::{NotificationType, ProcessRequest, StatusEvent, UIEvent},
};

#[derive(Clone, Debug)]
pub enum FilterOutputMetadata {
    Signature(Result<melib::email::pgp::SignaturesMetadata>),
    Decrypted(melib::email::pgp::SignaturesMetadata),
}

pub struct FilterOutput {
    attachment_raw: Option<(Attachment, Vec<u8>)>,
    notice: Option<Cow<'static, str>>,
    metadata: Option<FilterOutputMetadata>,
}

type FilterResult = std::result::Result<FilterOutput, (Error, Vec<u8>)>;

pub enum ViewFilterContent {
    Running {
        job_id: JobId,
        job_handle: JoinHandle<FilterResult>,
        view_settings: ViewSettings,
        fallback: Option<Box<Self>>,
    },
    Error {
        inner: Error,
    },
    Filtered {
        inner: String,
        metadata: Option<FilterOutputMetadata>,
    },
    InlineAttachments {
        parts: Vec<ViewFilter>,
        metadata: Option<FilterOutputMetadata>,
    },
}

impl ViewFilterContent {
    fn empty() -> Self {
        Self::Filtered {
            inner: String::new(),
            metadata: None,
        }
    }

    pub fn metadata(&self) -> Option<&FilterOutputMetadata> {
        let (Self::Filtered { ref metadata, .. } | Self::InlineAttachments { ref metadata, .. }) =
            self
        else {
            return None;
        };
        metadata.as_ref()
    }

    fn set_metadata(&mut self, val: Option<FilterOutputMetadata>) {
        let (Self::Filtered {
            ref mut metadata, ..
        }
        | Self::InlineAttachments {
            ref mut metadata, ..
        }) = self
        else {
            return;
        };
        *metadata = val;
    }

    fn inc_index(mut self, offset: usize) -> Self {
        if let Self::InlineAttachments { parts, .. } = &mut self {
            let mut stack = vec![];
            stack.extend(parts);
            while let Some(vf) = stack.pop() {
                vf.index += offset;
                if let Self::InlineAttachments { parts, .. } = &mut vf.body_text {
                    stack.extend(parts);
                }
            }
        }
        self
    }
}

impl std::fmt::Debug for ViewFilterContent {
    fn fmt(&self, fmt: &mut std::fmt::Formatter) -> std::fmt::Result {
        use ViewFilterContent::*;
        match self {
            Running {
                ref job_id,
                job_handle: _,
                fallback,
                view_settings: _,
            } => fmt
                .debug_struct(stringify!(ViewFilterContent::Running))
                .field("job_id", &job_id)
                .field("fallback", &fallback.is_some())
                .finish(),
            Error { ref inner } => fmt
                .debug_struct(stringify!(ViewFilterContent::Error))
                .field("error", inner)
                .finish(),
            Filtered {
                ref inner,
                ref metadata,
            } => fmt
                .debug_struct(stringify!(ViewFilterContent::Filtered))
                .field("body_text", &inner.trim_at_boundary(18))
                .field("body_text_len", &inner.len())
                .field("metadata", &metadata)
                .finish(),
            InlineAttachments {
                ref parts,
                ref metadata,
            } => fmt
                .debug_struct(stringify!(ViewFilterContent::InlineAttachments))
                .field("parts_no", &parts.len())
                .field("parts", &parts)
                .field("metadata", &metadata)
                .finish(),
        }
    }
}

pub struct ViewFilter {
    pub index: usize,
    pub filter_invocation: Option<String>,
    pub content_type: ContentType,
    pub unfiltered_content_type: Option<ContentType>,
    pub headers: Vec<(HeaderName, String)>,
    pub notice: Option<Cow<'static, str>>,
    /// Size of viewed attachment in bytes.
    pub size: usize,
    pub body_text: ViewFilterContent,
    pub unfiltered: Vec<u8>,
    pub cids: HashMap<String, (Option<String>, Vec<u8>)>,
    pub event_handler: Option<ProcessEventFn>,
    pub id: ComponentId,
}

impl std::fmt::Debug for ViewFilter {
    fn fmt(&self, fmt: &mut std::fmt::Formatter) -> std::fmt::Result {
        fmt.debug_struct(melib::identify!(ViewFilter))
            .field("index", &self.index)
            .field("filter_invocation", &self.filter_invocation)
            .field("content_type", &self.content_type.to_string())
            .field(
                "unfiltered_content_type",
                &self.unfiltered_content_type.as_ref().map(|c| c.to_string()),
            )
            .field("headers", &self.headers)
            .field("cids", &self.cids)
            .field("notice", &self.notice)
            .field("size", &self.size)
            .field("body_text", &self.body_text)
            .field("event_handler", &self.event_handler.is_some())
            .field("id", &self.id)
            .finish()
    }
}

impl std::fmt::Display for ViewFilter {
    fn fmt(&self, fmt: &mut std::fmt::Formatter) -> std::fmt::Result {
        if let Some(f) = self.filter_invocation.as_deref() {
            write!(fmt, "{f}")
        } else {
            write!(
                fmt,
                "{}",
                self.unfiltered_content_type
                    .as_ref()
                    .unwrap_or(&self.content_type)
            )
        }
    }
}

type AttachmentPath = SmallVec<[usize; 8]>;

impl ViewFilter {
    pub fn new_html(
        main: &Attachment,
        path: AttachmentPath,
        view_settings: &ViewSettings,
        context: &Context,
    ) -> Self {
        fn run(cmd: &str, args: &[&str], bytes: &[u8]) -> Result<String> {
            let mut html_filter = Command::new(cmd)
                .args(args)
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .spawn()?;
            html_filter
                .stdin
                .as_mut()
                .ok_or("Failed to write to html filter stdin")?
                .write_all(bytes)
                .chain_err_summary(|| "Failed to write to html filter stdin")?;
            Ok(String::from_utf8_lossy(
                &html_filter
                    .wait_with_output()
                    .chain_err_summary(|| "Could not wait for process output")?
                    .stdout,
            )
            .into())
        }
        let mut parent_parts = vec![];
        let mut index = 0;
        let att = {
            let mut stack = vec![];
            let mut cursor = main;
            for i in &path {
                index += (*i).saturating_sub(1).max(1);
                if let ContentType::Multipart {
                    kind: MultipartType::Related,
                    ref parts,
                    ..
                } = cursor.content_type
                {
                    parent_parts.extend(parts);
                }
                stack.extend(cursor.parts().iter().take(*i));
                while let Some(att) = stack.pop() {
                    index += 1;
                    stack.extend(att.parts());
                }
                cursor = &cursor.parts()[*i];
            }
            cursor
        };

        let settings = &context.settings;
        let (filter_invocation, cmd, args): (
            Cow<'static, str>,
            &'static str,
            SmallVec<[Cow<'static, str>; 8]>,
        ) = if let Some(filter_invocation) = settings.pager.html_filter.as_ref() {
            (
                filter_invocation.to_string().into(),
                "sh",
                smallvec::smallvec!["-c".into(), filter_invocation.to_string().into()],
            )
        } else {
            (
                "w3m -I utf-8 -T text/html -o display_link_number=1".into(),
                "w3m",
                smallvec::smallvec!["-I".into(), "utf-8".into(), "-T".into(), "text/html".into()],
            )
        };
        let bytes: Vec<u8> = att.decode(view_settings.charset.into());
        let mut cids = HashMap::default();
        for p in parent_parts {
            if let Some(cid) = p.content_id() {
                let cid = format!("cid:{cid}");
                cids.insert(
                    cid,
                    (
                        p.filename().map(|c| {
                            percent_encoding::utf8_percent_encode(
                                c.as_ref(),
                                percent_encoding::RESERVED,
                            )
                            .to_string()
                        }),
                        p.decode(view_settings.charset.into()),
                    ),
                );
            }
        }

        let filter_invocation2 = filter_invocation.to_string();
        let bytes2 = bytes.clone();
        let open_html_shortcut = settings.shortcuts.envelope_view.open_html.clone();
        let job = async move {
            let filter_invocation = filter_invocation2;
            let bytes = bytes2;
            let borrowed_args = args
                .iter()
                .map(|a| a.as_ref())
                .collect::<SmallVec<[&str; 8]>>();
            match run(cmd, &borrowed_args, &bytes) {
                Err(err) => Err((
                    Error::new(format!(
                        "Failed to start html filter process `{filter_invocation}`",
                    ))
                    .set_source(Some(Box::new(err)))
                    .set_kind(ErrorKind::External),
                    bytes,
                )),
                Ok(body_text) => {
                    let mut att = AttachmentBuilder::default();
                    att.set_raw(body_text.into_bytes()).set_body_to_raw();
                    Ok(FilterOutput {
                        attachment_raw: Some((att.build(), bytes)),
                        notice: Some(
                            format!(
                                "Text piped through `{filter_invocation}` Press \
                                 `{open_html_shortcut}` to open in web browser."
                            )
                            .into(),
                        ),
                        metadata: None,
                    })
                }
            }
        };
        let mut job_handle = context.main_loop_handler.job_executor.spawn(
            filter_invocation.to_string().into(),
            job,
            IsAsync::Blocking,
        );
        let mut retval = Self {
            index,
            filter_invocation: Some(filter_invocation.to_string()),
            content_type: att.content_type.clone(),
            unfiltered_content_type: None,
            size: att.size(),
            notice: None,
            headers: vec![],
            cids,
            unfiltered: bytes,
            body_text: ViewFilterContent::empty(),
            event_handler: None,
            id: ComponentId::default(),
        };
        if let Ok(Some(job_result)) = try_recv_timeout!(&mut job_handle.chan) {
            retval.body_text = ViewFilterContent::Running {
                job_id: job_handle.job_id,
                job_handle,
                fallback: None,
                view_settings: view_settings.clone(),
            };
            retval.event_handler = Some(Self::html_process_event);
            retval.process_job_result(Ok(job_result), view_settings, context);
            return retval;
        }
        Self {
            body_text: ViewFilterContent::Running {
                job_id: job_handle.job_id,
                job_handle,
                fallback: None,
                view_settings: view_settings.clone(),
            },
            ..retval
        }
    }

    pub fn new_attachment(
        main: &Attachment,
        path: AttachmentPath,
        view_settings: &ViewSettings,
        context: &Context,
    ) -> Self {
        let mut parent_parts = vec![];
        let mut index = 0;
        let att = {
            let mut stack = vec![];
            let mut cursor = main;
            for i in &path {
                index += (*i).saturating_sub(1).max(1);
                if let ContentType::Multipart {
                    kind: MultipartType::Related,
                    ref parts,
                    ..
                } = cursor.content_type
                {
                    parent_parts.extend(parts);
                }
                stack.extend(cursor.parts().iter().take(*i));
                while let Some(att) = stack.pop() {
                    index += 1;
                    stack.extend(att.parts());
                }
                cursor = &cursor.parts()[*i];
            }
            cursor
        };
        let mut cids = HashMap::default();
        for p in parent_parts {
            if let Some(cid) = p.content_id() {
                let cid = format!("cid:{cid}");
                cids.insert(
                    cid,
                    (
                        p.filename().map(|c| {
                            percent_encoding::utf8_percent_encode(
                                c.as_ref(),
                                percent_encoding::RESERVED,
                            )
                            .to_string()
                        }),
                        p.decode(view_settings.charset.into()),
                    ),
                );
            }
        }
        if matches!(
            att.content_type,
            ContentType::Other { .. } | ContentType::OctetStream { .. }
        ) && att.content_disposition.kind.is_inline()
        {
            if att.size() <= 1024 * 1024 * 20 {
                let bytes = att.decode(view_settings.charset.into());
                if let Ok(text) = String::from_utf8(bytes) {
                    return Self {
                        index,
                        filter_invocation: None,
                        content_type: att.content_type.clone(),
                        unfiltered_content_type: None,
                        size: att.size(),
                        notice: None,
                        headers: vec![],
                        cids,
                        unfiltered: text.as_bytes().to_vec(),
                        body_text: ViewFilterContent::Filtered {
                            inner: text,
                            metadata: None,
                        },
                        event_handler: None,
                        id: ComponentId::default(),
                    };
                }
            }
            return Self {
                index,
                filter_invocation: None,
                content_type: att.content_type.clone(),
                unfiltered_content_type: None,
                size: att.size(),
                notice: None,
                headers: vec![],
                cids,
                unfiltered: att.decode(view_settings.charset.into()),
                body_text: ViewFilterContent::empty(),
                event_handler: None,
                id: ComponentId::default(),
            };
        }
        if let ContentType::Multipart {
            kind: MultipartType::Alternative,
            ref parts,
            ..
        } = att.content_type
        {
            if parts.is_empty() {
                return Self {
                    index,
                    filter_invocation: None,
                    content_type: att.content_type.clone(),
                    unfiltered_content_type: None,
                    size: att.size(),
                    notice: None,
                    headers: vec![],
                    cids,
                    unfiltered: att.decode(view_settings.charset.into()),
                    body_text: ViewFilterContent::empty(),
                    event_handler: None,
                    id: ComponentId::default(),
                };
            }
            let mut chosen_attachment_idx = 0;
            let html_attachment_idx = parts
                .iter()
                .position(|a| a.content_type == "text/html")
                .unwrap_or(0);
            if view_settings.auto_choose_multipart_alternative {
                if let Some(text_attachment_pos) =
                    parts.iter().position(|a| a.content_type == "text/plain")
                {
                    let bytes = parts[text_attachment_pos].body();
                    if bytes.trim().is_empty() {
                        if let Some(html_attachment_pos) =
                            parts.iter().position(|a| a.content_type == "text/html")
                        {
                            // Select html alternative since text/plain is empty
                            chosen_attachment_idx = html_attachment_pos;
                        }
                    } else {
                        // Select text/plain alternative
                        chosen_attachment_idx = text_attachment_pos;
                    }
                }
            }
            let mut path = path;
            path.push(chosen_attachment_idx);
            let mut retval = Self::new_attachment(main, path, view_settings, context);
            retval.event_handler = Some(Self::html_process_event);
            retval.unfiltered = parts[html_attachment_idx].decode(view_settings.charset.into());
            return retval;
        } else if let ContentType::Multipart {
            kind: MultipartType::Related | MultipartType::Mixed,
            ref parts,
            ..
        } = att.content_type
        {
            return Self {
                index,
                filter_invocation: None,
                content_type: att.content_type.clone(),
                unfiltered_content_type: None,
                size: att.size(),
                notice: None,
                headers: vec![],
                cids,
                body_text: ViewFilterContent::InlineAttachments {
                    parts: (0..parts.len())
                        .into_iter()
                        .map(|i| {
                            let mut path = path.clone();
                            path.push(i);
                            Self::new_attachment(main, path, view_settings, context)
                        })
                        .collect::<Vec<Self>>(),
                    metadata: None,
                },
                unfiltered: att.decode(view_settings.charset.into()),
                event_handler: None,
                id: ComponentId::default(),
            };
        }
        if att.is_html() {
            return Self::new_html(main, path, view_settings, context);
        }
        if matches!(
            att.content_type,
            ContentType::Multipart {
                kind: MultipartType::Digest,
                ..
            }
        ) {
            return Self {
                index,
                filter_invocation: None,
                content_type: att.content_type.clone(),
                unfiltered_content_type: None,
                size: att.size(),
                notice: None,
                headers: vec![],
                cids,
                body_text: ViewFilterContent::empty(),
                unfiltered: vec![],
                event_handler: None,
                id: ComponentId::default(),
            };
        } else if let ContentType::Multipart {
            kind: MultipartType::Signed,
            ref parts,
            ref boundary,
            ref parameters,
        } = att.content_type
        {
            if parts.len() == 2 && parts[1].content_type == "application/pgp-signature" {
                if !view_settings.auto_verify_signatures.is_true() {
                    let att = Attachment {
                        content_type: ContentType::Multipart {
                            kind: MultipartType::Mixed,
                            parts: parts.clone(),
                            parameters: parameters.clone(),
                            boundary: boundary.clone(),
                        },
                        ..att.clone()
                    };
                    return Self {
                        index,
                        notice: Some("Unverified signature".into()),
                        unfiltered_content_type: Some(att.content_type.clone()),
                        ..Self::new_attachment(&att, SmallVec::new(), view_settings, context)
                    };
                }
                let verify_fut = {
                    let att = att.clone();
                    let pgp_backend = view_settings.pgp_backend_choice.clone();
                    async move {
                        let result = match pgp_backend.instantiate() {
                            Ok(b) => crate::mail::pgp::verify(b, att).await,
                            Err(err) => Err(err),
                        };
                        let (notice, metadata) = match result {
                            Ok(comment) => (
                                Some("Signed".into()),
                                Some(FilterOutputMetadata::Signature(Ok(comment))),
                            ),
                            Err(err) => (
                                Some("Has invalid signature".into()),
                                Some(FilterOutputMetadata::Signature(Err(err))),
                            ),
                        };
                        Ok(FilterOutput {
                            attachment_raw: None,
                            notice,
                            metadata,
                        })
                    }
                };
                let mut job_handle = context.main_loop_handler.job_executor.spawn(
                    "pgp::verify".into(),
                    verify_fut,
                    IsAsync::Blocking,
                );
                let body_text = {
                    let vf = {
                        let a = Attachment {
                            content_type: ContentType::Multipart {
                                kind: MultipartType::Mixed,
                                parts: parts.clone(),
                                parameters: parameters.clone(),
                                boundary: boundary.clone(),
                            },
                            ..att.clone()
                        };
                        Self::new_attachment(&a, SmallVec::new(), view_settings, context)
                            .inc_index(index)
                    };
                    vf.body_text
                };
                let mut retval = Self {
                    index,
                    filter_invocation: Some("pgp::verify".into()),
                    content_type: att.content_type.clone(),
                    unfiltered_content_type: None,
                    size: att.size(),
                    notice: None,
                    headers: vec![],
                    cids,
                    body_text: ViewFilterContent::empty(),
                    unfiltered: att.decode(Default::default()).to_vec(),
                    event_handler: None,
                    id: ComponentId::default(),
                };
                if let Ok(Some(job_result)) = try_recv_timeout!(&mut job_handle.chan) {
                    retval.body_text = ViewFilterContent::Running {
                        job_id: job_handle.job_id,
                        job_handle,
                        fallback: Some(Box::new(body_text)),
                        view_settings: view_settings.clone(),
                    };
                    retval.event_handler = None;
                    retval.process_job_result(Ok(job_result), view_settings, context);
                    return retval;
                }
                return Self {
                    body_text: ViewFilterContent::Running {
                        job_id: job_handle.job_id,
                        job_handle,
                        fallback: Some(Box::new(body_text)),
                        view_settings: view_settings.clone(),
                    },
                    ..retval
                };
            }
        } else if let ContentType::Multipart {
            kind: MultipartType::Encrypted,
            ..
        } = att.content_type
        {
            let bytes = att.decode(Default::default()).to_vec();
            let decrypt_fut = {
                let pgp_backend = view_settings.pgp_backend_choice.clone();
                let att = att.clone();
                async move {
                    let backend = pgp_backend
                        .instantiate()
                        .map_err(|err| (err, bytes.clone()))?;
                    let (metadata, bytes) = crate::mail::pgp::decrypt(backend, att)
                        .await
                        .map_err(|err| (err, bytes))?;
                    Ok(FilterOutput {
                        attachment_raw: Some((AttachmentBuilder::new(&bytes).build(), bytes)),
                        notice: Some("Decrypted content".into()),
                        metadata: Some(FilterOutputMetadata::Decrypted(metadata)),
                    })
                }
            };
            let mut job_handle = context.main_loop_handler.job_executor.spawn(
                "pgp::decrypt".into(),
                decrypt_fut,
                IsAsync::Blocking,
            );
            let mut retval = Self {
                index,
                filter_invocation: Some("pgp::decrypt".into()),
                content_type: att.content_type.clone(),
                unfiltered_content_type: None,
                size: att.size(),
                notice: None,
                headers: vec![],
                cids,
                body_text: ViewFilterContent::empty(),
                unfiltered: att.decode(Default::default()).to_vec(),
                event_handler: None,
                id: ComponentId::default(),
            };
            if let Ok(Some(job_result)) = try_recv_timeout!(&mut job_handle.chan) {
                retval.body_text = ViewFilterContent::Running {
                    job_id: job_handle.job_id,
                    job_handle,
                    fallback: None,
                    view_settings: view_settings.clone(),
                };
                retval.event_handler = None;
                retval.process_job_result(Ok(job_result), view_settings, context);
            } else {
                retval.body_text = ViewFilterContent::Running {
                    job_id: job_handle.job_id,
                    job_handle,
                    fallback: None,
                    view_settings: view_settings.clone(),
                };
            }
            return retval;
        }
        if let ContentType::Text {
            kind: Text::Plain, ..
        } = att.content_type
        {
            let content = att.text(Text::Plain);
            if content
                .trim_start()
                .starts_with("-----BEGIN PGP MESSAGE-----")
                && content.trim_end().ends_with("-----END PGP MESSAGE-----")
            {
                let bytes = content.trim().to_string().into_bytes();
                let decrypt_fut = {
                    let pgp_backend = view_settings.pgp_backend_choice.clone();
                    let att = att.clone();
                    async move {
                        let backend = pgp_backend
                            .instantiate()
                            .map_err(|err| (err, bytes.clone()))?;
                        let (metadata, bytes) = crate::mail::pgp::decrypt(backend, att)
                            .await
                            .map_err(|err| (err, bytes))?;
                        Ok(FilterOutput {
                            attachment_raw: Some((AttachmentBuilder::new(&bytes).build(), bytes)),
                            notice: Some("Decrypted cleartext content".into()),
                            metadata: Some(FilterOutputMetadata::Decrypted(metadata)),
                        })
                    }
                };
                let mut job_handle = context.main_loop_handler.job_executor.spawn(
                    "pgp::decrypt".into(),
                    decrypt_fut,
                    IsAsync::Blocking,
                );
                let mut retval = Self {
                    index,
                    filter_invocation: Some("pgp::decrypt".into()),
                    content_type: att.content_type.clone(),
                    unfiltered_content_type: None,
                    size: att.size(),
                    notice: None,
                    headers: vec![],
                    cids,
                    body_text: ViewFilterContent::empty(),
                    unfiltered: content.into_bytes(),
                    event_handler: None,
                    id: ComponentId::default(),
                };
                if let Ok(Some(job_result)) = try_recv_timeout!(&mut job_handle.chan) {
                    retval.body_text = ViewFilterContent::Running {
                        job_id: job_handle.job_id,
                        job_handle,
                        fallback: None,
                        view_settings: view_settings.clone(),
                    };
                    retval.event_handler = None;
                    retval.process_job_result(Ok(job_result), view_settings, context);
                    return retval;
                }
                return Self {
                    body_text: ViewFilterContent::Running {
                        job_id: job_handle.job_id,
                        job_handle,
                        fallback: None,
                        view_settings: view_settings.clone(),
                    },
                    ..retval
                };
            }
        }
        if matches!(att.content_type, ContentType::MessageRfc822) {
            let unfiltered = att.decode(view_settings.charset.into());
            match melib::email::Envelope::from_bytes(&unfiltered, None).map(|env| {
                let root_attachment = env.body_bytes(unfiltered.as_slice());
                (
                    env,
                    Self::new_attachment(&root_attachment, SmallVec::new(), view_settings, context),
                )
            }) {
                Ok((env, vf)) => {
                    return Self {
                        index,
                        filter_invocation: None,
                        content_type: att.content_type.clone(),
                        unfiltered_content_type: None,
                        notice: None,
                        size: att.size(),
                        headers: view_settings
                            .header_iter(&env)
                            .map(|(hdr, val)| (hdr.clone(), val.into()))
                            .collect::<Vec<_>>(),
                        cids,
                        body_text: ViewFilterContent::InlineAttachments {
                            parts: vec![vf.inc_index(index + 1)],
                            metadata: None,
                        },
                        unfiltered,
                        event_handler: None,
                        id: ComponentId::default(),
                    };
                }
                Err(err) => {
                    let filtered = String::from_utf8_lossy(unfiltered.as_slice()).into();
                    return Self {
                        index,
                        filter_invocation: None,
                        content_type: att.content_type.clone(),
                        unfiltered_content_type: None,
                        size: att.size(),
                        notice: Some(format!("Could not parse attached e-mail: {err}").into()),
                        headers: vec![],
                        cids,
                        body_text: ViewFilterContent::Filtered {
                            inner: filtered,
                            metadata: None,
                        },
                        unfiltered,
                        event_handler: None,
                        id: ComponentId::default(),
                    };
                }
            }
        }

        let (notice, body_text) =
            if !path.is_empty() && att.content_disposition.kind.is_attachment() {
                let notice = if let Some(filename) = att.filename() {
                    Some(format!("Attachment \"{filename}\"").into())
                } else {
                    Some("Attachment".into())
                };
                (notice, ViewFilterContent::empty())
            } else if let ContentType::Text { kind, .. } = &att.content_type {
                (
                    att.filename()
                        .map(|filename| format!("Attachment \"{filename}\"").into()),
                    ViewFilterContent::Filtered {
                        inner: att.text(kind.clone()),
                        metadata: None,
                    },
                )
            } else {
                (
                    att.filename()
                        .map(|filename| format!("Attachment \"{filename}\"").into()),
                    ViewFilterContent::Filtered {
                        inner: String::from_utf8_lossy(&att.decode(view_settings.charset.into()))
                            .into(),
                        metadata: None,
                    },
                )
            };
        Self {
            index,
            filter_invocation: None,
            content_type: att.content_type.clone(),
            unfiltered_content_type: None,
            size: att.size(),
            notice,
            headers: vec![],
            cids,
            body_text,
            unfiltered: att.decode(view_settings.charset.into()),
            event_handler: None,
            id: ComponentId::default(),
        }
    }

    pub fn launch_html_open(&self, context: &mut Context) -> Result<()> {
        let command = context
            .settings
            .pager
            .html_open
            .as_ref()
            .map(|s| Cow::Owned(format!("{s} %f")))
            .or_else(|| query_default_app("text/html").ok().map(Cow::Owned));
        let command = if cfg!(target_os = "macos") {
            command.or(Some(Cow::Borrowed("open %f")))
        } else if cfg!(target_os = "linux") {
            command.or(Some(Cow::Borrowed("xdg-open %f")))
        } else {
            command
        };
        let Some(command) = command else {
            return Err(Error::new(
                "Couldn't find a default application for html files",
            ));
        };
        let mut temporary_files = vec![];
        let unfiltered = if self.cids.is_empty() {
            Cow::Borrowed(&self.unfiltered)
        } else {
            let mut unfiltered = self.unfiltered.clone();
            for (cid, (filename, bytes)) in &self.cids {
                let f = context.create_temp_file(bytes, filename.as_deref(), None, None)?;
                unfiltered =
                    unfiltered.replace(cid.as_bytes(), f.path().display().to_string().as_bytes());
                temporary_files.push(f);
            }
            Cow::Owned(unfiltered)
        };
        let p = context.create_temp_file(unfiltered.as_ref(), None, None, Some("html"))?;
        let (exec, args) =
            desktop_exec_to_command(&command, p.path().display().to_string(), false)?;
        temporary_files.push(p);
        context
            .replies
            .push_back(UIEvent::ProcessRequest(Box::new(ProcessRequest {
                owner: Some(self.id),
                command: {
                    let mut cmd = Command::new(exec);
                    cmd.args(args)
                        .stdin(Stdio::piped())
                        .stdout(Stdio::piped())
                        .stderr(Stdio::piped());
                    cmd
                },
                spawn: None,
                result_cb: None,
                temporary_files,
            })));
        Ok(())
    }

    fn html_process_event(self_: &mut Self, event: &mut UIEvent, context: &mut Context) -> bool {
        if matches!(event, UIEvent::Input(key) if *key == context.settings.shortcuts.envelope_view.open_html)
        {
            if let Err(err) = self_.launch_html_open(context) {
                context.replies.push_back(UIEvent::Notification {
                    title: "Could not open html file".into(),
                    body: None,
                    kind: NotificationType::Error(err.kind),
                    source: Some(err),
                });
            }
            return true;
        }
        false
    }

    pub fn contains_job_id(&self, match_job_id: JobId) -> bool {
        if let ViewFilterContent::Running { ref job_id, .. } = self.body_text {
            return *job_id == match_job_id;
        }
        if let ViewFilterContent::InlineAttachments { ref parts, .. } = self.body_text {
            return parts.iter().any(|p| p.contains_job_id(match_job_id));
        }
        false
    }

    fn job_process_event(&mut self, event: &mut UIEvent, context: &mut Context) -> bool {
        if matches!(event, UIEvent::StatusEvent(StatusEvent::JobFinished(ref job_id)) if self.contains_job_id(*job_id))
        {
            if matches!(self.body_text, ViewFilterContent::Running { .. }) {
                if let ViewFilterContent::Running {
                    job_id: _,
                    mut job_handle,
                    view_settings,
                    fallback,
                } = std::mem::replace(&mut self.body_text, ViewFilterContent::empty())
                {
                    let job_result = job_handle.try_recv().map_err(Into::into);
                    self.process_job_result(job_result, &view_settings, context);
                    if let Some(fallback) = fallback {
                        self.body_text = *fallback;
                    }
                }
                return true;
            }
            if let ViewFilterContent::InlineAttachments { ref mut parts, .. } = self.body_text {
                return parts
                    .iter_mut()
                    .any(|p| p.job_process_event(event, context));
            }
        }
        false
    }

    fn process_job_result(
        &mut self,
        result: std::result::Result<FilterResult, Error>,
        view_settings: &ViewSettings,
        context: &Context,
    ) {
        match result {
            Err(err) => {
                self.event_handler = None;
                /* Job was canceled or worker panicked */
                self.body_text = ViewFilterContent::Error {
                    inner: Error::new("Job failed").set_source(Some(Box::new(err))),
                };
                self.notice = Some(
                    format!(
                        "{} failed",
                        self.filter_invocation.as_deref().unwrap_or("task")
                    )
                    .into(),
                );
            }
            Ok(Err((error, bytes))) => {
                self.event_handler = None;
                self.body_text = ViewFilterContent::Error { inner: error };
                self.unfiltered = bytes;
                self.notice = Some(
                    format!(
                        "{} failed",
                        self.filter_invocation.as_deref().unwrap_or("task")
                    )
                    .into(),
                );
            }
            Ok(Ok(output)) => {
                let FilterOutput {
                    attachment_raw,
                    notice,
                    metadata,
                } = output;
                self.event_handler = None;
                if let Some((attachment, raw)) = attachment_raw {
                    let new_self =
                        Self::new_attachment(&attachment, SmallVec::new(), view_settings, context);
                    if self.content_type.is_text_html() {
                        self.event_handler = Some(Self::html_process_event);
                    }
                    if new_self.content_type != self.content_type {
                        self.unfiltered_content_type = Some(self.content_type.clone());
                        self.content_type = new_self.content_type.clone();
                    }
                    self.body_text = new_self.body_text.inc_index(self.index + 1);
                    self.unfiltered = raw;
                }
                if self.body_text.metadata().is_none() {
                    self.body_text.set_metadata(metadata);
                }
                self.notice = notice;
            }
        }
    }

    fn inc_index(mut self, offset: usize) -> Self {
        self.index += offset;
        self.body_text = self.body_text.inc_index(offset);
        self
    }
}

impl Component for ViewFilter {
    fn draw(&mut self, _: &mut CellBuffer, _: Area, _: &mut Context) {}
    fn process_event(&mut self, event: &mut UIEvent, context: &mut Context) -> bool {
        if Self::job_process_event(self, event, context) {
            return true;
        }
        if let Some(ref mut f) = self.event_handler {
            if f(self, event, context) {
                return true;
            }
        }
        if let ViewFilterContent::InlineAttachments { ref mut parts, .. } = self.body_text {
            return parts.iter_mut().any(|p| p.process_event(event, context));
        }
        false
    }

    fn is_dirty(&self) -> bool {
        false
    }

    fn set_dirty(&mut self, _: bool) {}

    fn id(&self) -> ComponentId {
        self.id
    }
}
