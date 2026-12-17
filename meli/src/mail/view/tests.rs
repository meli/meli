//
// meli
//
// Copyright 2023 Manos Pitsidianakis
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

use std::collections::VecDeque;

use melib::email::attachments::{Attachment, AttachmentBuilder};
use smallvec::SmallVec;

use crate::{
    mail::view::{
        filters::{ViewFilter, ViewFilterContent},
        ViewSettings,
    },
    state::Context,
    types::UIEvent,
};

macro_rules! flatten_and_assert_eq {
    ($value:expr, $eq:expr) => {{
        let value: &ViewFilter = $value;
        let eq = $eq;

        let mut stack = VecDeque::new();
        stack.push_back(value);
        let mut flattened_output = vec![];
        while let Some(vf) = stack.pop_front() {
            flattened_output.push(vf);

            if let ViewFilterContent::InlineAttachments { parts, .. } = &vf.body_text {
                stack.extend(parts);
            }
        }
        if flattened_output.len() != eq.len() {
            eprintln!("flattened_output = {flattened_output:?}, eq = {eq:?}");
        }
        assert_eq!(flattened_output.len(), eq.len());
        for (i, (index, content_type, unfiltered_content_type)) in eq.into_iter().enumerate() {
            assert_eq!(flattened_output[i].index, index);
            assert_eq!(&flattened_output[i].content_type.to_string(), content_type);
            assert_eq!(
                flattened_output[i]
                    .unfiltered_content_type
                    .as_ref()
                    .map(|c| c.to_string()),
                unfiltered_content_type
            );
        }
        flattened_output
    }};
}

const RFC2392: &str = r#"Date: Sat, 01 Aug 1998 02:00:00 +0200
From: foo1@bar.net
To: foo2@bar.net
Subject: A simple example
Mime-Version: 1.0
Message-ID: <rfc2392-section2@example.com>
Content-Type: multipart/related; boundary="boundary-example-1";
 type=Text/HTML

--boundary-example-1
Content-Type: Text/HTML; charset=US-ASCII

to the other body part, for example through a statement such as:
<IMG SRC="cid:foo4*foo1@bar.net" ALT="IETF logo">

--boundary-example-1
Content-ID: <foo4*foo1@bar.net>
Content-Type: IMAGE/GIF; name=ietf-logo.gif
Content-Transfer-Encoding: BASE64

R0lGODlhKgAXAPcAACEeHiUjIzAtLTUzMzg1NTw5OUZEREhGRkxJSV5WQ1RSUmVjY2lmZmpoaHNx
cYd6V76mXbqlZr6oZbekabmlaraldLqoc7ane7aofMiybsu2eM25eoSCgouKipaUlJiXl7aqh7Wq
ibWsk760lb61mKWkpKmoqLKuorWxp7WzrLq2rLa1tb27tbe3ube4u7q7vcOzhMy8i8m9l8C+uNTE
k9bHmNjJnMPAuNzTt9/Wury8wb/AxMLCxMjHxsvJwsXGycfIy8rKzdLRzNjVy83O0c/Q09LT1NjX
19bW2dfY2trb3Obh0uXi2N/f4d/g4uPj5O3q4ebm6Ofo6ejo6Ojo6unp6+nq6+rq7Orr7Ovs7e3s
7Ozs7e3t7e7t7e3t7u7u7u7u7+rq6vDt4vDw8PDw8fHx8fHx8vLy8vLy8/Pz8/X08fT08/f28vPz
9PT09PT09fX19fX19vX29vb29/f39/T09Pj39fj49vn49/f4+Pj4+fr5+Pr6+fn6+vr6+vv7+/v7
/Pz8/Pz8/f39/f39/v7+/v7//////////wAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA
AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA
AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA
AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA
AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA
AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA
AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAACH5BAAAAAAALAAAAAAqABcA
AAj/AA8JHEhQ4BoiWwhuIbKGYBMkBSNKnIjkxY+Eh9b80EEkj8AnO3QomUhSYkUdOn6s0YiSI44h
PFoiyWGn5ECMCpG0DCJlSxCUL0BAoJACZYsKEGoQXINzoJMdIwci4fFEZ5AnQYJECfIiBFGvK1xU
uLDCgo2BRXjg5OFDRYoUQsSs0amDqhCsKK+SIKojKIWxL3SUtQHFx1sWPEYWeEBhwgQLG2C4aKki
A4mWOkhomIFZRgzML2JsoEB6QgIOh5Qo0dHixZM1NS5MRhEhxAQRKEVEuBFlo0glSJ7weKE2Y8UV
iXFu+fFEIB4aGE5EwJ3itu6iRJ4AUdIkZBInFwkqywnSsGB55zQg4EaZIoKEon0ZPsGs5PxA+yTX
LEnSkggTJkTIdMhyKO3QnE0I8keeQT9BJNAWMR2IIIJN2LdGEwVtIeGEHHbo4YcghijiiCSah999
W6Q4EVMpnmhQixmt4UADLppggAILbDgQBwYcYMACTe14IwdBlLCGAge46AEAHbzgYhAdBNCAkxIt
IEAJQSjBw5EIKAnAAQ64eEgQAXxAEgMBIOCBQQp0KZEHAXjgg5g+xEnSAgP4gBGXXg5wwBET1bnm
RAsUgFNAADs=

--boundary-example-1--
"#;

const RFC2046_MESSAGE_RFC822_HEAD: &str = r#"Date: Sat, 01 Aug 1998 02:00:00 +0200
From: foo1@bar.net
To: foo2@bar.net
Subject: A simple example
Mime-Version: 1.0
Message-ID: <rfc2046@example.com>
Content-Type: multipart/mixed; boundary="boundary-rfc2026"

--boundary-rfc2026
Content-Type: text/plain; charset=US-ASCII

foobar

--boundary-rfc2026
Content-Type: message/rfc822
Content-Transfer-Encoding: 8bit

"#;

const RFC2046_MESSAGE_RFC822_TAIL: &str = r#"

--boundary-rfc2026--
"#;

const RFC2046_MULTIPART_MIXED: &str = r#"From: Moderator-Address
To: Recipient-List
Date: Mon, 22 Mar 1994 13:34:51 +0000
Subject: Internet Digest, volume 42
MIME-Version: 1.0
Content-Type: multipart/mixed;
 boundary="---- main boundary ----"

------ main boundary ----

...Introductory text or table of contents...

------ main boundary ----
Content-Type: multipart/digest;
           boundary="---- next message ----"

------ next message ----

From: someone-else
Date: Fri, 26 Mar 1993 11:13:32 +0200
Subject: my opinion

...body goes here ...

------ next message ----

From: someone-else-again
Date: Fri, 26 Mar 1993 10:07:13 -0500
Subject: my different opinion

... another body goes here ...

------ next message ------

------ main boundary ------
"#;

#[test_fork::fork]
#[test]
fn test_view_filter_text_plain() {
    let bytes = b"Content-Transfer-Encoding: 8bit
Content-Type: text/plain; charset=utf-8

foobar
";
    let settings = ViewSettings::default();
    let tempdir = tempfile::tempdir().unwrap();
    let ctx = Context::new_mock(&tempdir);
    let att: Attachment = AttachmentBuilder::new(bytes).build();
    let value = ViewFilter::new_attachment(&att, SmallVec::new(), &settings, &ctx);
    flatten_and_assert_eq!(&value, [(0, "text/plain", None)]);
}

#[test_fork::fork]
#[test]
fn test_view_filter_text_html() {
    let bytes = b"Content-Transfer-Encoding: 8bit
Content-Type: text/html

foobar
";
    let settings = ViewSettings::default();
    let tempdir = tempfile::tempdir().unwrap();
    let ctx = Context::new_mock(&tempdir);
    let att: Attachment = AttachmentBuilder::new(bytes).build();
    let value = ViewFilter::new_attachment(&att, SmallVec::new(), &settings, &ctx);
    flatten_and_assert_eq!(&value, [(0, "text/html", None)]);
}

#[test_fork::fork]
#[test]
fn test_view_filter_multipart_alternative_plain_and_html() {
    let bytes = b"Content-Transfer-Encoding: 8bit
Content-Type: multipart/alternative; boundary=\"0000000000000000000000000000\"

--0000000000000000000000000000
Content-Type: text/plain; charset=\"UTF-8\"
Content-Transfer-Encoding: 8bit

plain foobar

--0000000000000000000000000000
Content-Type: text/html; charset=\"UTF-8\"
Content-Transfer-Encoding: 8bit

html foobar
";
    let settings = ViewSettings {
        auto_choose_multipart_alternative: true,
        ..ViewSettings::default()
    };

    let tempdir = tempfile::tempdir().unwrap();
    let ctx = Context::new_mock(&tempdir);
    let att: Attachment = AttachmentBuilder::new(bytes).build();
    let value = ViewFilter::new_attachment(&att, SmallVec::new(), &settings, &ctx);
    flatten_and_assert_eq!(&value, [(1, "text/plain", None)]);
}

#[test_fork::fork]
#[test]
fn test_view_filter_multipart_alternative_empty_plain_and_html() {
    let bytes = b"Content-Transfer-Encoding: 8bit
Content-Type: multipart/alternative; boundary=\"0000000000000000000000000000\"

--0000000000000000000000000000
Content-Type: text/plain; charset=\"UTF-8\"
Content-Transfer-Encoding: 8bit

--0000000000000000000000000000
Content-Type: text/html; charset=\"UTF-8\"
Content-Transfer-Encoding: 8bit

html foobar
";
    let mut settings = ViewSettings {
        auto_choose_multipart_alternative: true,
        ..ViewSettings::default()
    };

    let tempdir = tempfile::tempdir().unwrap();
    let ctx = Context::new_mock(&tempdir);
    let att: Attachment = AttachmentBuilder::new(bytes).build();
    let value = ViewFilter::new_attachment(&att, SmallVec::new(), &settings, &ctx);
    flatten_and_assert_eq!(&value, [(2, "text/html", None)]);

    settings.auto_choose_multipart_alternative = false;

    let value = ViewFilter::new_attachment(&att, SmallVec::new(), &settings, &ctx);
    flatten_and_assert_eq!(&value, [(1, "text/plain", None)]);
}

#[test_fork::fork]
#[test]
fn test_view_filter_multipart_relative_cids() {
    let settings = ViewSettings::default();

    let tempdir = tempfile::tempdir().unwrap();
    let mut ctx = Context::new_mock(&tempdir);
    ctx.settings.pager.html_open = Some("echo".into());

    let att: Attachment = AttachmentBuilder::new(RFC2392.as_bytes()).build();
    let value = ViewFilter::new_attachment(&att, SmallVec::new(), &settings, &ctx);
    flatten_and_assert_eq!(
        &value,
        [
            (0, "multipart/related", None),
            (1, "text/html", None),
            (2, "IMAGE/GIF", None)
        ]
    );
    let ViewFilterContent::InlineAttachments { parts, .. } = &value.body_text else {
        panic!(
            "expected ViewFilterContent::InlineAttachments got: {:?}",
            value.body_text
        );
    };
    assert_eq!(parts.len(), 2, "expected two parts: {parts:?}");
    parts[0].launch_html_open(&mut ctx).unwrap();
    assert_eq!(
        ctx.temporary_files.len(),
        2,
        "expected two temporary_files: {:?}",
        ctx.temporary_files
    );
    let reply = ctx.replies.pop_front().expect("ProcessRequest");
    let UIEvent::ProcessRequest(reply) = reply else {
        panic!("expected ProcessRequest, got: {reply:?}");
    };
    assert_eq!(
        reply.command.get_program(),
        "echo",
        "expected html_open in process request: {reply:?}",
    );
    assert_eq!(
        reply.command.get_args().collect::<Vec<_>>(),
        vec![ctx.temporary_files[1].path().display().to_string().as_str()],
        "expected html_open in process request: {reply:?}",
    );
    let html_path = ctx
        .temporary_files
        .iter()
        .find_map(|f| {
            if f.path().extension().unwrap() == "html" {
                Some(f.path())
            } else {
                None
            }
        })
        .unwrap();
    let gif_path = ctx
        .temporary_files
        .iter()
        .find_map(|f| {
            if f.path().extension().unwrap() == "gif" {
                Some(f.path())
            } else {
                None
            }
        })
        .unwrap();

    let rendered_html = std::fs::read_to_string(html_path).unwrap();
    assert_eq!(
        &rendered_html,
        &format!(
            "to the other body part, for example through a statement such as:\n<IMG SRC=\"{}\" \
             ALT=\"IETF logo\">\n",
            gif_path.display()
        )
    );
    drop(ctx);
    _ = tempdir.close();
}

#[test_fork::fork]
#[test]
fn test_view_filter_multipart_digest() {
    let settings = ViewSettings::default();

    let tempdir = tempfile::tempdir().unwrap();
    let ctx = Context::new_mock(&tempdir);

    {
        let mail = RFC2046_MULTIPART_MIXED.as_bytes().to_vec();

        let att: Attachment = AttachmentBuilder::new(&mail).build();
        melib::email::Mail::new(mail, None).expect("Could not parse mail");

        let value = ViewFilter::new_attachment(&att, SmallVec::new(), &settings, &ctx);
        flatten_and_assert_eq!(
            &value,
            [
                (0, "multipart/mixed", None),
                (1, "text/plain", None),
                (2, "multipart/digest", None),
            ]
        );
    }
    drop(ctx);
    _ = tempdir.close();
}

#[test_fork::fork]
#[test]
fn test_view_filter_message_rfc822() {
    let settings = ViewSettings::default();

    let tempdir = tempfile::tempdir().unwrap();
    let ctx = Context::new_mock(&tempdir);

    {
        // Valid message/rfc822
        let mut mail = RFC2046_MESSAGE_RFC822_HEAD.as_bytes().to_vec();
        mail.extend(RFC2392.as_bytes().to_vec());
        mail.extend(RFC2046_MESSAGE_RFC822_TAIL.as_bytes().to_vec());

        let att: Attachment = AttachmentBuilder::new(&mail).build();
        melib::email::Mail::new(mail, None).expect("Could not parse mail");
        let value = ViewFilter::new_attachment(&att, SmallVec::new(), &settings, &ctx);
        flatten_and_assert_eq!(
            &value,
            [
                (0, "multipart/mixed", None),
                (1, "text/plain", None),
                (2, "message/rfc822", None),
                (3, "multipart/related", None),
                (4, "text/html", None),
                (5, "IMAGE/GIF", None)
            ]
        );
    }
    {
        // Invalid message/rfc822
        let mut mail = RFC2046_MESSAGE_RFC822_HEAD.as_bytes().to_vec();
        mail.extend(
            r#"
            af asdf ah faf jfs fasf 

            asdf jiah a

            asdfu


"#
            .as_bytes()
            .to_vec(),
        );
        mail.extend(RFC2046_MESSAGE_RFC822_TAIL.as_bytes().to_vec());

        let att: Attachment = AttachmentBuilder::new(&mail).build();
        let value = ViewFilter::new_attachment(&att, SmallVec::new(), &settings, &ctx);
        let flattened_output = flatten_and_assert_eq!(
            &value,
            [
                (0, "multipart/mixed", None),
                (1, "text/plain", None),
                (2, "message/rfc822", None),
            ]
        );
        assert_eq!(
            flattened_output[2].notice,
            Some("Could not parse attached e-mail: Couldn't parse mail.".into())
        );
    }
    drop(ctx);
    _ = tempdir.close();
}

#[cfg(feature = "gpgme")]
#[test_fork::fork]
#[test]
fn test_view_filter_pgp() {
    use melib::{
        email::{
            attachment_types::ContentType,
            attachments::{Attachment, AttachmentBuilder},
            compose::Draft,
            pgp::Key,
            Mail,
        },
        utils::logging::{LogLevel, Logger},
    };

    use crate::{
        components::Component as _,
        conf::pgp::PGPBackendChoice,
        mail::pgp::{
            encrypt_filter, sign_filter,
            tests::{setup_gpgme_ctx, PRIVKEY},
        },
        types::{StatusEvent, ThreadEvent, UIEvent},
    };

    let _logger = Logger::new_with(LogLevel::TRACE, true);
    let settings = ViewSettings {
        pgp_backend_choice: PGPBackendChoice::GpgME,
        ..ViewSettings::default()
    };

    let tempdir = tempfile::tempdir().unwrap();
    let mut ctx = Context::new_mock(&tempdir);
    let Some(mut gpgme_ctx) = setup_gpgme_ctx(&tempdir) else {
        return;
    };

    // Add private key
    gpgme_ctx
        .import_key(gpgme_ctx.new_data_mem(PRIVKEY).unwrap())
        .unwrap();

    // Retrieve public key
    let pubkey: Key = smol::block_on(gpgme_ctx.keylist(false, None).unwrap())
        .unwrap()
        .into_iter()
        .find(|key| key.fingerprint() == "AEDC11FBCE2D746BF8BF7166CC2E963C99975163")
        .unwrap()
        .into();
    {
        // Encrypted
        {
            let mut draft = Draft::default();
            draft.set_body("foobar\r\n\r\n".into());
            draft
                .try_set_header("From", "user@example.org".into())
                .unwrap();
            draft
                .try_set_header("To", "user@example.org".into())
                .unwrap();
            let unsigned_body_attachment: AttachmentBuilder = Attachment::new(
                ContentType::default(),
                Default::default(),
                std::mem::take(&mut draft.body).into_bytes(),
            )
            .into();
            let body: AttachmentBuilder =
                smol::block_on((encrypt_filter(
                    PGPBackendChoice::GpgME,
                    None,
                    None,
                    None,
                    None,
                    vec![pubkey.clone()],
                )
                .unwrap())(unsigned_body_attachment))
                .unwrap();

            draft.attachments.insert(0, body);
            let raw_mail = draft.finalise().unwrap();
            let mail = Mail::new(raw_mail.into_bytes(), None).expect("Could not parse mail");
            let mut value =
                ViewFilter::new_attachment(&mail.body(), SmallVec::new(), &settings, &ctx);
            assert_eq!(&value.content_type.to_string(), "multipart/encrypted");
            assert_eq!(value.index, 0);
            loop {
                let event = ctx.receiver.recv().unwrap();
                if let ThreadEvent::JobFinished(job_id) = event {
                    let mut event = UIEvent::StatusEvent(StatusEvent::JobFinished(job_id));
                    if value.process_event(&mut event, &mut ctx) {
                        break;
                    }
                }
            }
            flatten_and_assert_eq!(
                &value,
                [(0, "text/plain", Some("multipart/encrypted".to_string()),),]
            );
        }
        // Signed
        {
            let mut draft = Draft::default();
            draft.set_body("foobar\r\n\r\n".into());
            draft
                .try_set_header("From", "user@example.org".into())
                .unwrap();
            draft
                .try_set_header("To", "user@example.org".into())
                .unwrap();
            let unsigned_body_attachment: AttachmentBuilder = Attachment::new(
                ContentType::default(),
                Default::default(),
                std::mem::take(&mut draft.body).into_bytes(),
            )
            .into();
            let body: AttachmentBuilder =
                smol::block_on((sign_filter(
                    PGPBackendChoice::GpgME,
                    None,
                    vec![pubkey.clone()],
                )
                .unwrap())(unsigned_body_attachment))
                .unwrap();

            draft.attachments.insert(0, body);
            let raw_mail = draft.finalise().unwrap();
            let mail = Mail::new(raw_mail.into_bytes(), None).expect("Could not parse mail");
            let mut value =
                ViewFilter::new_attachment(&mail.body(), SmallVec::new(), &settings, &ctx);
            assert_eq!(&value.content_type.to_string(), "multipart/signed");
            assert_eq!(value.index, 0);
            loop {
                let event = ctx.receiver.recv().unwrap();
                if let ThreadEvent::JobFinished(job_id) = event {
                    let mut event = UIEvent::StatusEvent(StatusEvent::JobFinished(job_id));
                    if value.process_event(&mut event, &mut ctx) {
                        break;
                    }
                }
            }
            flatten_and_assert_eq!(
                &value,
                [
                    (0, "multipart/signed", None),
                    (1, "text/plain", None),
                    (2, "application/pgp-signature", None),
                ]
            );
        }
        // Encrypted and signed
        {
            let mut draft = Draft::default();
            draft.set_body("foobar\r\n\r\n".into());
            draft
                .try_set_header("From", "user@example.org".into())
                .unwrap();
            draft
                .try_set_header("To", "user@example.org".into())
                .unwrap();
            let unsigned_body_attachment: AttachmentBuilder = Attachment::new(
                ContentType::default(),
                Default::default(),
                std::mem::take(&mut draft.body).into_bytes(),
            )
            .into();
            let signed_body_attachment: AttachmentBuilder =
                smol::block_on((sign_filter(
                    PGPBackendChoice::GpgME,
                    None,
                    vec![pubkey.clone()],
                )
                .unwrap())(unsigned_body_attachment))
                .unwrap();
            let body: AttachmentBuilder =
                smol::block_on((encrypt_filter(
                    PGPBackendChoice::GpgME,
                    None,
                    None,
                    Some(vec![pubkey.clone()]),
                    None,
                    vec![pubkey],
                )
                .unwrap())(signed_body_attachment))
                .unwrap();

            draft.attachments.insert(0, body);
            let raw_mail = draft.finalise().unwrap();
            let mail = Mail::new(raw_mail.into_bytes(), None).expect("Could not parse mail");
            let mut value =
                ViewFilter::new_attachment(&mail.body(), SmallVec::new(), &settings, &ctx);
            assert_eq!(&value.content_type.to_string(), "multipart/encrypted");
            assert_eq!(value.index, 0);
            let mut jobs = 2;
            while jobs > 0 {
                let event = ctx.receiver.recv().unwrap();
                if let ThreadEvent::JobFinished(job_id) = event {
                    let mut event = UIEvent::StatusEvent(StatusEvent::JobFinished(job_id));
                    if value.process_event(&mut event, &mut ctx) {
                        jobs -= 1;
                    }
                }
            }
            flatten_and_assert_eq!(
                &value,
                [
                    (
                        0,
                        "multipart/signed",
                        Some("multipart/encrypted".to_string()),
                    ),
                    (1, "text/plain", None),
                    (2, "application/pgp-signature", None),
                ]
            );
        }
    }

    drop(ctx);
    _ = tempdir.close();
}
