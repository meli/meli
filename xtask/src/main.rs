//
// meli
//
// Copyright 2026 - Manos Pitsidianakis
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

#![allow(clippy::print_stderr, clippy::print_stdout)]

use std::error::Error;

mod config_macros;
mod unicode;

fn main() {
    if let Err(err) = run_app() {
        eprintln!("{err}");
        std::process::exit(-1);
    }
}

fn confoverrides() -> Result<(), Box<dyn Error>> {
    use std::path::Path;
    std::env::set_current_dir(Path::new("./meli"))?;
    let mut confoverride = vec![];
    config_macros::override_derive(config_macros::LIST, &mut confoverride);
    let confoverride = std::str::from_utf8(&confoverride)?;
    print!("{confoverride}");
    Ok(())
}

fn run_app() -> Result<(), Box<dyn Error>> {
    let task = std::env::args().nth(1);
    match task.as_deref() {
        Some("ucd-tables") => unicode::ucd_tables()?,
        Some("confoverrides") => confoverrides()?,
        _ => print_help(),
    }
    Ok(())
}

fn print_help() {
    eprintln!(
        "Tasks:

confoverrides            rebuild meli/src/conf/overrides.rs
ucd-tables               generate unicode tables",
    )
}
