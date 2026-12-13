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

use std::{
    env, fs,
    io::Read as _,
    path::{Path, PathBuf},
};

use flate2::bufread::GzDecoder;
use melib::{
    error::{Error, Result},
    utils::shellexpand::ShellExpandTrait as _,
};

pub const POSSIBLE_VALUES: &[&str] = &[
    "meli",
    "meli.1",
    "conf",
    "meli.conf",
    "meli.conf.5",
    "meli.conf.examples",
    "meli.conf.examples.5",
    "themes",
    "meli-themes",
    "meli-themes.5",
    "guide",
    "meli.7",
];

pub fn parse_manpage(src: &str) -> Result<ManPages> {
    match src {
        "" | "meli" | "meli.1" | "main" => Ok(ManPages::Main),
        "meli.7" | "guide" => Ok(ManPages::Guide),
        "meli.conf" | "meli.conf.5" | "conf" | "config" | "configuration" => Ok(ManPages::Conf),
        "meli-themes" | "meli-themes.5" | "themes" | "theming" | "theme" => Ok(ManPages::Themes),
        "meli.conf.examples" | "meli.conf.examples.5" => Ok(ManPages::ConfExamples),
        _ => Err(Error::new(format!("Invalid documentation page {src:?}"))),
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
/// Choose manpage
pub enum ManPages {
    /// meli(1)
    Main = 0,
    /// meli.conf(5)
    Conf = 1,
    /// meli-themes(5)
    Themes = 2,
    /// meli(7)
    Guide = 3,
    /// meli.conf.examples(5)
    ConfExamples = 4,
}

impl std::fmt::Display for ManPages {
    fn fmt(&self, fmt: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(
            fmt,
            "{}",
            match self {
                Self::Main => "meli.1",
                Self::Conf => "meli.conf.5",
                Self::ConfExamples => "meli.conf.examples.5",
                Self::Themes => "meli-themes.5",
                Self::Guide => "meli.7",
            }
        )
    }
}

impl ManPages {
    const MANPAGES: [&'static [u8]; 5] = [
        include_bytes!(concat!(env!("OUT_DIR"), "/meli.txt.gz")),
        include_bytes!(concat!(env!("OUT_DIR"), "/meli.conf.txt.gz")),
        include_bytes!(concat!(env!("OUT_DIR"), "/meli-themes.txt.gz")),
        include_bytes!(concat!(env!("OUT_DIR"), "/meli.7.txt.gz")),
        include_bytes!(concat!(env!("OUT_DIR"), "/meli.conf.examples.txt.gz")),
    ];
    const MANPAGES_MDOC: [&'static [u8]; 5] = [
        include_bytes!(concat!(env!("OUT_DIR"), "/meli.mdoc.gz")),
        include_bytes!(concat!(env!("OUT_DIR"), "/meli.conf.mdoc.gz")),
        include_bytes!(concat!(env!("OUT_DIR"), "/meli-themes.mdoc.gz")),
        include_bytes!(concat!(env!("OUT_DIR"), "/meli.7.mdoc.gz")),
        include_bytes!(concat!(env!("OUT_DIR"), "/meli.conf.examples.mdoc.gz")),
    ];

    pub fn install(destination: Option<PathBuf>) -> Result<PathBuf> {
        fn path_valid(p: &Path, tries: &mut Vec<PathBuf>) -> bool {
            tries.push(p.into());
            let p = p.expand();
            matches!(p.try_exists(), Ok(true))
                && p.is_dir()
                && fs::metadata(p)
                    .ok()
                    .map(|m| !m.permissions().readonly())
                    .unwrap_or(false)
        }

        let mut tries = vec![];
        let Some(mut path) = destination
            .filter(|p| path_valid(p, &mut tries))
            .or_else(|| {
                if let Some(paths) = env::var_os("MANPATH") {
                    if let Some(path) = env::split_paths(&paths).find(|p| path_valid(p, &mut tries))
                    {
                        return Some(path);
                    }
                }
                None
            })
            .or_else(|| {
                #[allow(deprecated)]
                env::home_dir()
                    .map(|p| p.join(".local").join("share").join("man"))
                    .filter(|p| path_valid(p, &mut tries))
            })
        else {
            return Err(format!("Could not write to any of these paths: {tries:?}").into());
        };
        path = path.expand();

        for (p, dir) in [
            (Self::Main, "man1"),
            (Self::Conf, "man5"),
            (Self::ConfExamples, "man5"),
            (Self::Themes, "man5"),
            (Self::Guide, "man7"),
        ] {
            let text = crate::subcommands::man(p, true)?;
            path.push(dir);
            std::fs::create_dir_all(&path).map_err(|err| {
                Error::new(format!("Could not create {} directory", path.display()))
                    .set_related_path(Some(&path))
                    .set_source(Some(Box::new(err)))
            })?;
            path.push(p.to_string());

            fs::write(&path, text.as_bytes()).map_err(|err| {
                Error::new(format!("Could not write to {}", path.display()))
                    .set_related_path(Some(&path))
                    .set_source(Some(Box::new(err)))
            })?;
            log::trace!("Installed {} to {}", p, path.display());
            path.pop();
            path.pop();
        }

        Ok(path)
    }

    pub fn mdoc_gz(self) -> &'static [u8] {
        Self::MANPAGES_MDOC[self as usize]
    }

    pub fn text_gz(self) -> &'static [u8] {
        Self::MANPAGES[self as usize]
    }

    pub fn read(self, source: bool) -> Result<String> {
        let mut gz = GzDecoder::new(if source {
            self.mdoc_gz()
        } else {
            self.text_gz()
        });
        let mut v = gz
            .header()
            .and_then(|hdr| hdr.comment())
            .and_then(|size| {
                Some(String::with_capacity(
                    str::parse::<usize>(std::str::from_utf8(size).ok()?).ok()?,
                ))
            })
            .ok_or_else(|| format!("{self:?} was not compressed with size comment header"))?;
        gz.read_to_string(&mut v)?;

        Ok(v)
    }

    /// Remove mandoc backspace markup
    ///
    /// Equivalent to piping through `col -b -x` where
    ///
    /// ```text
    /// -b, --no-backspaces    do not output backspaces
    /// -x, --spaces           convert tabs to spaces
    /// ```
    ///
    /// See `col(1)` for details
    pub fn remove_markup(input: &str) -> String {
        let mut out = String::with_capacity(input.len());
        let mut iter = input.chars();
        let mut line_buffer = String::new();
        while let Some(c) = iter.next() {
            if c == '\u{a0}' {
                line_buffer.push(' ');
                continue;
            }
            if ['\u{2007}', '\u{fe0e}', '\u{fe0f}'].contains(&c) {
                continue;
            }
            if !c.is_ascii() || c.is_ascii_graphic() {
                line_buffer.push(c);
                continue;
            }
            match c {
                '\x08' => {
                    // backspace
                    line_buffer.pop();
                }
                '\r' => {
                    line_buffer.clear();
                }
                '\x1b' => {
                    // ESC
                    _ = iter.next();
                }
                '\n' | ' ' => {
                    line_buffer.push(c);
                    out.extend(line_buffer.drain(..));
                }
                '\x0f' => {
                    // activate the G0 character set
                    // ignore
                }
                '\x0e' => {
                    // activate the G1 character set
                    // ignore
                }
                '\t' => {
                    line_buffer.push(' ');
                }
                '\x0b' => {
                    // vertical tab
                    // ignore
                }
                _ => {}
            }
        }
        out.extend(line_buffer.drain(..));

        out
    }
}

#[test]
fn markup() {
    use std::{
        io::Write as _,
        process::{Command, Stdio},
    };

    if !matches!(Command::new("sh")
                .arg("-c")
                .arg("command -v col")
                .stdout(Stdio::null())
                .stdin(Stdio::null())
                .stderr(Stdio::null()).output(), Ok(out) if out.status.success())
    {
        eprintln!("'col' binary not found in PATH, skipping test.");
        return;
    }
    fn remove_markup_col(input: &str) -> Result<String> {
        let mut child = Command::new("col")
            .arg("-b")
            .arg("-x")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()?;
        child.stdin.as_mut().unwrap().write_all(input.as_bytes())?;
        Ok(String::from_utf8_lossy(&child.wait_with_output()?.stdout).to_string())
    }

    for man in [
        ManPages::Main,
        ManPages::Conf,
        ManPages::Themes,
        ManPages::Guide,
        ManPages::ConfExamples,
    ] {
        let text = man.read(false).unwrap();
        let text = ManPages::remove_markup(&text);
        let text2 = remove_markup_col(&text).unwrap();
        if text != text2 {
            for (i, (l, r)) in text.lines().zip(text2.lines()).enumerate() {
                if l != r {
                    eprintln!("{i}: our: {l:?}");
                    eprintln!("{i}: col: {r:?}");
                }
            }
            assert_eq!(&text, &text2);
        }
    }
}
