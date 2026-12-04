/*
 * meli - pager
 *
 * Copyright 2020 Manos Pitsidianakis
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

use melib::{
    error::{Error, ErrorKind, Result, ResultIntoError as _},
    text::{Line, LineBreakText, Reflow},
};

use crate::{
    components::prelude::*,
    conf::themes::ThemeAttribute,
    jobs::{IsAsync, JoinHandle},
    terminal::embedded::EmbeddedGrid,
    types::{
        Link, LinkKind, NotificationType, ProcessRequest, ProcessResultFn, SpawnInteractionFn,
    },
    utilities::{widgets::ScrollBar, SearchMovement, SearchPattern},
};

/// A pager for text.
/// `Pager` holds its own content in its own `CellBuffer` and when `draw` is
/// called, it draws the current view of the text. It is responsible for
/// scrolling etc.
#[derive(Debug, Default)]
pub struct Pager {
    title: String,
    text: String,
    cursor: (usize, usize),
    reflow: Reflow,
    height: usize,
    width: usize,
    minimum_width: usize,
    search: Option<SearchPattern>,
    dirty: bool,

    colors: ThemeAttribute,
    initialised: bool,
    filter_cmd: Option<String>,
    show_scrollbar: bool,
    /// At the last draw, were the visible columns plus horizontal cursor less
    /// than total width? Used to decide whether to accept `scroll_right`
    /// key events.
    cols_lt_width: bool,
    /// At the last draw, were the visible rows plus vertical cursor less than
    /// total height? Used to decide whether to accept `scroll_down` key
    /// events.
    rows_lt_height: bool,
    filtered_content: Option<(String, EmbeddedGrid)>,
    filter_job: Option<(String, JoinHandle<Result<EmbeddedGrid>>)>,
    text_lines: Vec<Line>,
    line_breaker: LineBreakText,
    movement: Option<PageMovement>,
    id: ComponentId,
}

impl Clone for Pager {
    fn clone(&self) -> Self {
        Self {
            title: self.title.clone(),
            filter_job: None,
            text: self.text.clone(),
            cursor: self.cursor,
            reflow: self.reflow,
            height: self.height,
            width: self.width,
            minimum_width: self.minimum_width,
            search: self.search.clone(),
            dirty: true,
            colors: self.colors,
            initialised: false,
            filter_cmd: self.filter_cmd.clone(),
            show_scrollbar: self.show_scrollbar,
            cols_lt_width: self.cols_lt_width,
            rows_lt_height: self.rows_lt_height,
            filtered_content: self.filtered_content.clone(),
            text_lines: self.text_lines.clone(),
            line_breaker: self.line_breaker.clone(),
            movement: self.movement,
            id: ComponentId::default(),
        }
    }
}

impl std::fmt::Display for Pager {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(
            f,
            "{}",
            if self.title.trim().is_empty() {
                "pager"
            } else {
                &self.title
            }
        )
    }
}

impl Pager {
    const PAGES_AHEAD_TO_RENDER_NO: usize = 16;

    pub fn new(context: &Context) -> Self {
        let mut ret = Self {
            minimum_width: context.settings.pager.minimum_width,
            ..Self::default()
        };
        ret.set_colors(crate::conf::theme_value(context, "theme_default"))
            .set_reflow(if context.settings.pager.split_long_lines {
                Reflow::All
            } else {
                Reflow::No
            });
        ret
    }

    pub fn with_title(mut self, title: String) -> Self {
        self.title = title;
        self
    }

    pub fn with_show_scrollbar(mut self, new_val: bool) -> Self {
        self.show_scrollbar = new_val;
        self
    }

    pub fn set_show_scrollbar(&mut self, new_val: bool) -> &mut Self {
        self.show_scrollbar = new_val;
        self
    }

    pub fn set_colors(&mut self, new_val: ThemeAttribute) -> &mut Self {
        self.colors = new_val;
        self
    }

    pub fn set_reflow(&mut self, new_val: Reflow) -> &mut Self {
        self.reflow = new_val;
        self
    }

    pub fn set_initialised(&mut self, new_val: bool) -> &mut Self {
        self.initialised = new_val;
        self
    }

    pub fn set_title(&mut self, title: String) -> &mut Self {
        self.title = title;
        self
    }

    pub fn reflow(&self) -> Reflow {
        self.reflow
    }

    pub fn update_from_str(&mut self, text: &str, mut width: Option<usize>) {
        if let Some(ref mut width) = width.as_mut() {
            if **width < self.minimum_width {
                **width = self.minimum_width;
            }
        }

        self.text = text.to_string();
        self.text_lines.clear();
        self.line_breaker = LineBreakText::new(self.text.clone(), self.reflow, width);
        self.height = 0;
        self.width = 0;
        self.search = None;
        self.set_dirty(true);
        self.initialised = false;
        self.cursor = (0, 0);
    }

    pub fn from_string(
        text: String,
        context: &Context,
        cursor_pos: Option<usize>,
        colors: ThemeAttribute,
    ) -> Self {
        Self {
            text,
            text_lines: vec![],
            reflow: if context.settings.pager.split_long_lines {
                Reflow::All
            } else {
                Reflow::No
            },
            cursor: (0, cursor_pos.unwrap_or(0)),
            height: 1,
            width: 1,
            minimum_width: context.settings.pager.minimum_width,
            initialised: false,
            dirty: true,
            id: ComponentId::default(),
            filtered_content: None,
            filter_cmd: context.settings.pager.filter.clone(),
            colors,
            ..Default::default()
        }
    }

    pub fn filter(&mut self, cmd: &str, context: &Context) {
        if !self.initialised {
            self.filter_cmd = Some(cmd.to_string());
            return;
        }
        async fn filter_fut(
            bin: String,
            text: String,
            tab_width: u8,
            (cols, rows): (usize, usize),
        ) -> Result<EmbeddedGrid> {
            use std::{
                io::Write as _,
                process::{Command, Stdio},
            };
            let mut filter_child = Command::new("sh")
                .args(["-c", &bin])
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .spawn()
                .chain_err_summary(|| "Failed to start pager filter process")?;
            let stdin = filter_child.stdin.as_mut().ok_or("failed to open stdin")?;
            stdin
                .write_all(text.as_bytes())
                .chain_err_summary(|| "Failed to write to stdin")?;
            let out = filter_child
                .wait_with_output()
                .chain_err_summary(|| "Failed to wait on filter")?;
            if !out.status.success() {
                let mut err = Error::new("Failed to wait on filter").set_kind(ErrorKind::External);
                if !out.stderr.is_empty() {
                    err = err.set_summary(String::from_utf8_lossy(&out.stderr).to_string());
                }
                return Err(err);
            }
            let stdout = out.stdout;
            let mut dev_null = std::fs::File::open("/dev/null")?;
            let mut embedded = EmbeddedGrid::new();
            embedded.set_tab_width(tab_width);
            embedded.set_terminal_size(cols, rows);

            for b in stdout {
                embedded.process_byte(&mut dev_null, b);
            }
            Ok(embedded)
        }
        self.draw_lines_up_to(None, None);
        let tab_width = context.settings.terminal.tab_width;
        let size = self.size();
        let fut = Box::pin(filter_fut(
            cmd.to_string(),
            self.text.clone(),
            tab_width,
            size,
        ));
        let handle = context.main_loop_handler.job_executor.spawn(
            format!("Running pager filter {cmd}").into(),
            fut,
            IsAsync::Blocking,
        );
        self.filter_job = Some((cmd.to_string(), handle));
    }

    pub fn cursor_pos(&self) -> usize {
        self.cursor.1
    }

    pub fn size(&self) -> (usize, usize) {
        (self.width, self.height)
    }

    pub fn initialise(&mut self, grid: &mut CellBuffer, area: Area, context: &mut Context) {
        let mut width = area.width();
        if width < self.minimum_width {
            width = self.minimum_width;
        }
        if self.filtered_content.is_none() {
            if self.line_breaker.width() != Some(width) {
                let mut line_breaker =
                    LineBreakText::new(self.text.clone(), self.reflow, Some(width));
                if context.settings.terminal.ascii_drawing {
                    line_breaker.set_break_prefix(None);
                } else if let Some(break_prefix) = context.settings.pager.break_prefix.clone() {
                    line_breaker.set_break_prefix(
                        Some(break_prefix).filter(|s| !s.is_empty()).map(Into::into),
                    );
                }

                self.line_breaker = line_breaker;
                self.text_lines.clear();
            };
            self.height = self.text_lines.len();
            self.width = width;
            if let Some(ref mut search) = self.search {
                use melib::text::search::KMP as _;
                search.positions.clear();
                for (y, l) in self.text_lines.iter().enumerate() {
                    search.positions.extend(
                        l.content
                            .kmp_search(&search.pattern)
                            .into_iter()
                            .map(|offset| (y, offset)),
                    );
                }
                if let Some(pos) = search.positions.get(search.cursor) {
                    if self.cursor.1 > pos.0 || self.cursor.1 + area.height() < pos.0 {
                        self.cursor.1 = pos.0.saturating_sub(3);
                    }
                }
            }
            self.draw_lines_up_to(
                Some(area.height()),
                Some(self.cursor.1 + Self::PAGES_AHEAD_TO_RENDER_NO * area.height()),
            );
        }
        self.draw_page(grid, area, context);

        self.initialised = true;

        if let Some(filter_cmd) = self.filter_cmd.take() {
            self.filter(&filter_cmd, context);
            self.filter_cmd = Some(filter_cmd);
        }
    }

    pub fn draw_lines_up_to(&mut self, visible_rows: Option<usize>, up_to: Option<usize>) {
        if self.line_breaker.is_finished() || self.filtered_content.is_some() {
            return;
        }
        let old_lines_no = self.text_lines.len();
        if let Some(up_to) = up_to {
            if let Some(height) = visible_rows {
                if old_lines_no >= up_to + height {
                    return;
                }
                let new_lines_no = (up_to + height) - old_lines_no;
                self.text_lines
                    .extend(self.line_breaker.by_ref().take(new_lines_no));
            } else {
                self.text_lines.extend(self.line_breaker.by_ref());
            }
        } else {
            self.text_lines.extend(self.line_breaker.by_ref());
        }
        if let Some(ref mut search) = self.search {
            use melib::text::search::KMP as _;
            for (y, l) in self.text_lines.iter().enumerate().skip(old_lines_no) {
                search.positions.extend(
                    l.content
                        .kmp_search(&search.pattern)
                        .into_iter()
                        .map(|offset| (y, offset)),
                );
            }
        }
        self.height = self.text_lines.len();
    }

    fn draw_page(&mut self, grid: &mut CellBuffer, area: Area, context: &mut Context) {
        if let Some((ref cmd, ref content)) = self.filtered_content {
            grid.copy_area(
                content.buffer(),
                area,
                content
                    .area()
                    .skip_cols(self.cursor.0)
                    .skip_rows(self.cursor.1)
                    .take_cols(content.terminal_size().0.min(area.width()))
                    .take_rows(content.terminal_size().1.min(area.height())),
            );
            context
                .replies
                .push_back(UIEvent::StatusEvent(StatusEvent::UpdateSubStatus(
                    cmd.to_string(),
                )));
            return;
        }

        {
            let mut area2 = area;

            let finder = linkify::LinkFinder::new();
            let links = finder
                .links(&self.text)
                .filter_map(|l| {
                    Some(Link {
                        start: l.start(),
                        end: l.end(),
                        value: l.as_str().into(),
                        kind: match l.kind() {
                            linkify::LinkKind::Url => LinkKind::Url,
                            linkify::LinkKind::Email => LinkKind::Email,
                            _ => return None,
                        },
                    })
                })
                .collect::<Vec<Link<'_>>>();
            let mut cur_link_idx = 0;
            for l in self
                .text_lines
                .iter()
                .skip(self.cursor.1)
                .take(area2.height())
            {
                if area2.is_empty() {
                    break;
                }
                // Perform a simple scan pass over `links`, by keeping current link index to
                // consider in `cur_link_idx`.
                //
                // There are 4 comparison cases for a link span and a line span:
                //
                // 1. Link starts after current line.
                //
                //    ```text
                //                                    Link.start.......Link.end
                //    Start.....................end
                //    ```
                //
                //    Stop loop.
                // 2. Link starts within current line.
                //
                //    ```text
                //            Link.start.......Link.end
                //    Start.....................end
                //    ```
                //
                //    Set link and if there are no other links in this line, break.
                // 3. Link starts before this line but ends within this line.
                //
                //    ```text
                //    Link.start.......Link.end
                //             Start.....................end
                //    ```
                //
                //    Same as 2.
                // 4. Link ends before this current line.
                //
                //    ```text
                //    Link.start.......Link.end
                //                       Start.....................end
                //    ```
                //
                //    Continue loop.
                // 5. Set link if link contains entire line and break.
                while let Some(link) = links.get(cur_link_idx) {
                    if link.start >= l.end {
                        // 1.
                        break;
                    } else if (l.start..l.end).contains(&link.start)
                        || (l.start..=l.end).contains(&link.end)
                    {
                        // 2. or 3.
                        if (l.start..l.end).contains(&link.start) {
                            let skip_x = link.start - l.start + l.offset;
                            let len = if link.end > l.end {
                                l.content[skip_x..].grapheme_len()
                            } else {
                                link.value.grapheme_len()
                            };
                            let skip_x = l.content[..skip_x].grapheme_len();
                            let area = area2.nth_row(0).skip_cols(skip_x).take_cols(len);
                            let uri = grid.insert_uri(&link.value);
                            grid.set_uri(uri, area);
                        } else {
                            let skip_x = l.content[..l.offset].grapheme_len();
                            let len = if link.end > l.end {
                                l.content.grapheme_len()
                            } else {
                                link.value.grapheme_len().saturating_sub(
                                    link.value[..(l.start - link.start)].grapheme_len(),
                                )
                            };
                            let area = area2.nth_row(0).skip_cols(skip_x).take_cols(len);
                            let uri = grid.insert_uri(&link.value);
                            grid.set_uri(uri, area);
                        }
                        if link.end < l.end {
                            // In this case, there is more than one link in this line, so continue
                            // the scan.
                            cur_link_idx += 1;
                            continue;
                        }
                        break;
                    } else if l.start >= link.end {
                        // 4.
                        cur_link_idx += 1;
                        continue;
                    }
                    // 5.
                    if (link.start..link.end).contains(&l.start)
                        && (link.start..link.end).contains(&l.end)
                    {
                        let skip_x = l.content[..l.offset].grapheme_len();
                        let len = l.content.grapheme_len();
                        let area = area2.nth_row(0).skip_cols(skip_x).take_cols(len);
                        let uri = grid.insert_uri(&link.value);
                        grid.set_uri(uri, area);
                    }
                    break;
                }
                grid.write_string(
                    &l.content,
                    &ThemeAttribute {
                        attrs: Attr::DEFAULT,
                        ..self.colors
                    },
                    area2,
                    None,
                    None,
                );
                area2 = area2.skip_rows(1);
            }

            if area2.height() <= 1 {
                grid.clear_area(area2, crate::conf::theme_value(context, "theme_default"));
            }
        }

        {
            {
                let area3 = area;
                for text_formatter in
                    crate::conf::themes::text_format_regexps(context, "pager.envelope.body")
                {
                    let t = grid.insert_tag(text_formatter.tag);
                    for (i, l) in self
                        .text_lines
                        .iter()
                        .skip(self.cursor.1)
                        .enumerate()
                        .take(area3.height() + 1)
                    {
                        let i = i + area3.upper_left().1;
                        for (start, length) in text_formatter.regexp.find_iter(&l.content) {
                            let area = area3.nth_row(i).skip_cols(start).take_cols(length);
                            grid.set_tag(t, area);
                        }
                    }
                }
            }
            if let Some(ref mut search) = self.search {
                // Last row will be reserved for the "Results for ..." line.
                let area3 = area.skip_rows_from_end(1);
                let cursor_line = self.cursor.1;
                let results_attr = crate::conf::theme_value(context, "pager.highlight_search");
                let results_current_attr =
                    crate::conf::theme_value(context, "pager.highlight_search_current");
                search.cursor =
                    std::cmp::min(search.positions.len().saturating_sub(1), search.cursor);
                for (i, (y, offset)) in search
                    .positions
                    .iter()
                    .enumerate()
                    .filter(|(_, &(y, _))| y >= cursor_line && y < cursor_line + area3.height())
                {
                    let attr = if i == search.cursor {
                        results_current_attr
                    } else {
                        results_attr
                    };

                    let (y, x) = (*y, *offset);
                    let row_iter = grid.row_iter(
                        area3.nth_row(y - cursor_line),
                        x..x + search.pattern.grapheme_width(),
                        0,
                    );
                    debug_assert_eq!(row_iter.area().width(), search.pattern.grapheme_width());
                    for c in row_iter {
                        grid[c]
                            .set_fg(attr.fg)
                            .set_bg(attr.bg)
                            .set_attrs(attr.attrs);
                    }
                }
            }
        }
    }
}

impl Component for Pager {
    fn draw(&mut self, grid: &mut CellBuffer, area: Area, context: &mut Context) {
        if !self.is_dirty() {
            return;
        }

        if !self.initialised {
            self.initialise(grid, area, context);
        }

        self.dirty = false;

        if self.height == 0 || self.width == 0 {
            grid.clear_area(area, crate::conf::theme_value(context, "theme_default"));
            return;
        }

        let (mut cols, mut rows) = (area.width(), area.height());
        let (has_more_lines, (width, height)) = if self.filtered_content.is_some() {
            (false, (self.width, self.height))
        } else {
            (
                !self.line_breaker.is_finished(),
                (self.line_breaker.width().unwrap_or(cols), self.height),
            )
        };
        if cols < 2 || rows < 2 {
            return;
        }

        if self.show_scrollbar && rows < height {
            cols -= 1;
            rows -= 1;
        } else if self.search.is_some() {
            rows -= 1;
        }

        if self.show_scrollbar && cols < width {
            rows -= 1;
        }

        if let Some(mvm) = self.movement.take() {
            match mvm {
                PageMovement::Up(amount) => {
                    self.cursor.1 = self.cursor.1.saturating_sub(amount);
                }
                PageMovement::PageUp(multiplier) => {
                    self.cursor.1 = self.cursor.1.saturating_sub(rows * multiplier);
                }
                PageMovement::Down(amount) => {
                    if self.cursor.1 + amount + 1 < self.height {
                        self.cursor.1 += amount;
                    } else {
                        self.cursor.1 = self.height.saturating_sub(1);
                    }
                    self.draw_lines_up_to(
                        Some(area.height()),
                        Some(self.cursor.1 + Self::PAGES_AHEAD_TO_RENDER_NO * rows),
                    );
                }
                PageMovement::PageDown(multiplier) => {
                    if self.cursor.1 + rows * multiplier + 1 < self.height {
                        self.cursor.1 += rows * multiplier;
                    } else if self.cursor.1 + rows * multiplier > self.height {
                        self.cursor.1 = self.height.saturating_sub(1);
                    } else {
                        self.cursor.1 = (self.height / rows) * rows;
                    }
                    self.draw_lines_up_to(
                        Some(area.height()),
                        Some(self.cursor.1 + Self::PAGES_AHEAD_TO_RENDER_NO * rows),
                    );
                }
                PageMovement::Right(amount) => {
                    if self.cursor.0 + amount + 1 < self.width {
                        self.cursor.0 += amount;
                    } else {
                        self.cursor.0 = self.width.saturating_sub(1);
                    }
                }
                PageMovement::Left(amount) => {
                    self.cursor.0 = self.cursor.0.saturating_sub(amount);
                }
                PageMovement::Home => {
                    self.cursor.1 = 0;
                }
                PageMovement::End => {
                    self.draw_lines_up_to(Some(area.height()), None);
                    self.cursor.1 = self.height.saturating_sub(1);
                }
            }
        }

        if let Some(ref mut search) = self.search {
            if !search.positions.is_empty() {
                if let Some(mvm) = search.movement.take() {
                    match mvm {
                        SearchMovement::First | SearchMovement::Last => {
                            self.cursor.1 = search.positions[search.cursor].0;
                        }
                        SearchMovement::Previous => {
                            if self.cursor.1 > search.positions[search.cursor].0 {
                                self.cursor.1 = search.positions[search.cursor].0;
                            }
                        }
                        SearchMovement::Next => {
                            if self.cursor.1 + rows < search.positions[search.cursor].0 {
                                self.cursor.1 = search.positions[search.cursor].0;
                            }
                        }
                    }
                }
            }
        }

        grid.clear_area(area, crate::conf::theme_value(context, "theme_default"));

        self.cols_lt_width = cols + self.cursor.0 < width;
        self.rows_lt_height = rows + self.cursor.1 < height;

        self.cursor = (
            std::cmp::min(width.saturating_sub(cols), self.cursor.0),
            std::cmp::min(height.saturating_sub(rows), self.cursor.1),
        );
        self.draw_page(grid, area.take_cols(cols).take_rows(rows), context);
        if self.show_scrollbar && rows < height {
            ScrollBar::default().set_show_arrows(true).draw(
                grid,
                area.nth_col(area.width().saturating_sub(1)),
                context,
                /* position */
                self.cursor.1,
                /* visible_rows */
                rows,
                /* length */
                height,
            );
        }
        if self.show_scrollbar && cols < width {
            ScrollBar::default().set_show_arrows(true).draw_horizontal(
                grid,
                area.nth_row(area.height().saturating_sub(1)),
                context,
                self.cursor.0,
                cols,
                width,
            );
        }
        if (rows < height) || self.search.is_some() {
            const RESULTS_STR: &str = "Results for ";
            let shown_lines = self.cursor.1 + rows;
            let total_lines = height;
            if rows < height {
                context
                    .replies
                    .push_back(UIEvent::StatusEvent(StatusEvent::ScrollUpdate(
                        ScrollUpdate::Update {
                            id: self.id,
                            context: ScrollContext {
                                shown_lines,
                                total_lines,
                                has_more_lines,
                            },
                        },
                    )));
            } else {
                context
                    .replies
                    .push_back(UIEvent::StatusEvent(StatusEvent::ScrollUpdate(
                        ScrollUpdate::End(self.id),
                    )));
            };
            if let Some(ref search) = self.search {
                let status_message = format!(
                    "{results_str}{search_pattern}: {current_pos}/{total_results}{has_more_lines}",
                    results_str = RESULTS_STR,
                    search_pattern = search.pattern,
                    current_pos = if search.positions.is_empty() {
                        0
                    } else {
                        search.cursor + 1
                    },
                    total_results = search.positions.len(),
                    has_more_lines = if !has_more_lines { "" } else { "(+)" }
                );
                let mut attribute = crate::conf::theme_value(context, "status.bar");
                if !context.settings.terminal.use_color() {
                    attribute.attrs |= Attr::REVERSE;
                }
                grid.write_string(
                    &status_message,
                    &attribute,
                    area.nth_row(area.height().saturating_sub(1)),
                    None,
                    None,
                );
                /* set search pattern to italics */
                let start_x = RESULTS_STR.len();
                let row_iter = grid.row_iter(
                    area.nth_row(area.height().saturating_sub(1)),
                    start_x..(start_x + search.pattern.grapheme_width()),
                    0,
                );
                debug_assert_eq!(row_iter.area().width(), search.pattern.grapheme_width());
                for c in row_iter {
                    grid[c].set_attrs(attribute.attrs | Attr::ITALICS);
                }
            }
        }
        context.dirty_areas.push_back(area);
    }

    fn process_event(&mut self, event: &mut UIEvent, context: &mut Context) -> bool {
        let shortcuts = self.shortcuts(context);
        match event {
            UIEvent::ConfigReload { old_settings: _ } => {
                self.set_colors(crate::conf::theme_value(context, "theme_default"));
                self.set_dirty(true);
            }
            UIEvent::Input(ref key)
                if shortcut!(key == shortcuts[Shortcuts::PAGER]["scroll_up"])
                    && self.cursor.1 > 0 =>
            {
                self.movement = Some(PageMovement::Up(1));
                self.dirty = true;
                return true;
            }
            UIEvent::Input(ref key)
                if shortcut!(key == shortcuts[Shortcuts::PAGER]["scroll_down"])
                    && self.rows_lt_height =>
            {
                self.movement = Some(PageMovement::Down(1));
                self.dirty = true;
                return true;
            }
            UIEvent::Input(ref key)
                if shortcut!(key == shortcuts[Shortcuts::GENERAL]["scroll_left"])
                    && self.cursor.0 > 0 =>
            {
                self.movement = Some(PageMovement::Left(1));
                self.dirty = true;
                return true;
            }
            UIEvent::Input(ref key)
                if shortcut!(key == shortcuts[Shortcuts::GENERAL]["scroll_right"])
                    && self.cols_lt_width =>
            {
                self.movement = Some(PageMovement::Right(1));
                self.dirty = true;
                return true;
            }
            UIEvent::Input(ref key) if shortcut!(key == shortcuts[Shortcuts::PAGER]["page_up"]) => {
                self.movement = Some(PageMovement::PageUp(1));
                self.dirty = true;
                return true;
            }
            UIEvent::Input(ref key)
                if shortcut!(key == shortcuts[Shortcuts::PAGER]["page_down"]) =>
            {
                self.movement = Some(PageMovement::PageDown(1));
                self.dirty = true;
                return true;
            }
            UIEvent::Input(ref key)
                if shortcut!(key == shortcuts[Shortcuts::GENERAL]["home_page"]) =>
            {
                self.movement = Some(PageMovement::Home);
                self.dirty = true;
                return true;
            }
            UIEvent::Input(ref key)
                if shortcut!(key == shortcuts[Shortcuts::GENERAL]["end_page"]) =>
            {
                self.movement = Some(PageMovement::End);
                self.dirty = true;
                return true;
            }
            UIEvent::ChangeMode(UIMode::Normal) => {
                self.dirty = true;
            }
            UIEvent::Action(Action::View(ViewAction::Pipe { ref command })) => {
                use std::{
                    io::Write as _,
                    process::{Command, Stdio},
                };
                let command = command.clone();
                let bytes = self.text.clone().into_bytes();
                context
                    .replies
                    .push_back(UIEvent::ProcessRequest(Box::new(ProcessRequest {
                        owner: Some(self.id),
                        command: {
                            let mut cmd = Command::new("sh");
                            cmd.args(["-c", &command])
                                .stdin(Stdio::piped())
                                .stdout(Stdio::inherit())
                                .stderr(Stdio::inherit());
                            cmd
                        },
                        spawn: Some(SpawnInteractionFn(Box::new({
                            let command = command.clone();
                            move |mut child| {
                                let Some(mut stdin) = child.stdin.take() else {
                                    let _ = child.wait();
                                    return Err(Error::new(format!(
                                        "Could not open standard input of {command}"
                                    ))
                                    .set_kind(ErrorKind::External));
                                };
                                stdin.write_all(&bytes).chain_err_summary(|| {
                                    format!("Could not write to standard input of {command}")
                                })?;

                                Ok(child)
                            }
                        }))),
                        result_cb: ProcessResultFn(Box::new(move |output| {
                            if let Err(err) = output {
                                Some(Box::new(UIEvent::Notification {
                                    title: None,
                                    source: None,
                                    body: format!("{command} exited with error: {err}").into(),
                                    kind: Some(NotificationType::Info),
                                }))
                            } else {
                                Some(Box::new(UIEvent::Notification {
                                    title: None,
                                    source: None,
                                    body: format!("Pager text piped to {command}",).into(),
                                    kind: Some(NotificationType::Info),
                                }))
                            }
                        })),
                        temporary_files: vec![],
                    })));
                return true;
            }
            ev if matches!(ev, UIEvent::Action(Action::View(ViewAction::Filter(None))))
                || matches!(ev, UIEvent::Input(ref key)
                if shortcut!(key == shortcuts[Shortcuts::PAGER]["select_filter"])) =>
            {
                let filters = context
                    .settings
                    .pager
                    .named_filters
                    .iter()
                    .map(|(k, v)| (v.to_string(), k.to_string()))
                    .collect::<Vec<_>>();
                if filters.is_empty() {
                    context.replies.push_back(UIEvent::Notification {
                        title: None,
                        source: None,
                        body: "No filters set in [pager.named_filters].".into(),
                        kind: Some(NotificationType::Info),
                    });
                } else {
                    context.replies.push_back(UIEvent::GlobalUIDialog {
                        value: Box::new(UIDialog::new(
                            "select filter",
                            filters,
                            true,
                            Some(Box::new(
                                move |_id: ComponentId, results: &[String], context| {
                                    if let Some(result) = results.first().cloned() {
                                        context.replies.push_back(UIEvent::Action(Action::View(
                                            ViewAction::Filter(Some(result)),
                                        )));
                                    }
                                },
                            )),
                            context,
                        )),
                        parent: Some(self.id()),
                    });
                }
                return true;
            }
            UIEvent::Action(Action::View(ViewAction::Filter(Some(ref cmd)))) => {
                self.filter_cmd = Some(cmd.to_string());
                self.initialised = false;
                self.dirty = true;
                return true;
            }
            UIEvent::StatusEvent(StatusEvent::JobFinished(ref job_id))
                if self
                    .filter_job
                    .as_ref()
                    .map(|(_, h)| h == job_id)
                    .unwrap_or(false) =>
            {
                let (cmd, mut handle) = self.filter_job.take().unwrap();
                match handle.chan.try_recv() {
                    Err(_) => { /* filter was canceled */ }
                    Ok(None) => { /* something happened, perhaps a worker thread panicked */ }
                    Ok(Some(Ok(buf))) => {
                        let (width, height) = buf.terminal_size();
                        self.width = width;
                        self.height = height;
                        self.filtered_content = Some((cmd, buf));
                        self.initialised = false;
                        self.set_dirty(true);
                    }
                    Ok(Some(Err(err))) => {
                        context.replies.push_back(UIEvent::Notification {
                            title: Some("Could not run filter".into()),
                            source: None,
                            body: err.to_string().into(),
                            kind: Some(NotificationType::Error(err.kind)),
                        });
                    }
                }
            }
            UIEvent::Action(Action::Listing(ListingAction::Search { term: pattern, .. })) => {
                self.search = Some(SearchPattern {
                    pattern: pattern.to_string(),
                    positions: vec![],
                    cursor: 0,
                    movement: Some(SearchMovement::First),
                });
                self.initialised = false;
                self.dirty = true;
                return true;
            }
            UIEvent::Input(ref key)
                if shortcut!(key == shortcuts[Shortcuts::GENERAL]["search"]) =>
            {
                context
                    .replies
                    .push_back(UIEvent::CmdInput(Key::Paste("search ".to_string())));
                context
                    .replies
                    .push_back(UIEvent::ChangeMode(UIMode::Command));
                return true;
            }
            UIEvent::Input(ref key)
                if shortcut!(key == shortcuts[Shortcuts::GENERAL]["next_search_result"])
                    && self.search.is_some() =>
            {
                if let Some(ref mut search) = self.search {
                    search.movement = Some(SearchMovement::Next);
                    search.cursor += 1;
                    self.initialised = false;
                    self.dirty = true;
                    return true;
                }
            }
            UIEvent::Input(ref key)
                if shortcut!(key == shortcuts[Shortcuts::GENERAL]["previous_search_result"])
                    && self.search.is_some() =>
            {
                if let Some(ref mut search) = self.search {
                    search.movement = Some(SearchMovement::Previous);
                    search.cursor = search.cursor.saturating_sub(1);
                    self.initialised = false;
                    self.dirty = true;
                    return true;
                }
            }
            UIEvent::Input(Key::Esc) if self.search.is_some() => {
                self.search = None;
                self.initialised = false;
                self.dirty = true;
                return true;
            }
            UIEvent::Input(Key::Esc) if self.filtered_content.is_some() => {
                self.filter_cmd = None;
                self.filtered_content = None;
                self.initialised = false;
                self.dirty = true;
                context
                    .replies
                    .push_back(UIEvent::StatusEvent(StatusEvent::UpdateSubStatus(
                        String::new(),
                    )));
                return true;
            }
            UIEvent::Resize => {
                self.initialised = false;
                self.set_dirty(true);
            }
            UIEvent::VisibilityChange(true) => {
                self.set_dirty(true);
            }
            UIEvent::VisibilityChange(false) => {
                context
                    .replies
                    .push_back(UIEvent::StatusEvent(StatusEvent::ScrollUpdate(
                        ScrollUpdate::End(self.id),
                    )));
                context
                    .replies
                    .push_back(UIEvent::StatusEvent(StatusEvent::UpdateSubStatus(
                        String::new(),
                    )));
            }
            UIEvent::Input(ref key)
                if context.settings.shortcuts.pager.commands.iter().any(|cmd| {
                    if cmd.shortcut == *key {
                        for cmd in &cmd.command {
                            context.replies.push_back(UIEvent::Command(cmd.to_string()));
                        }
                        return true;
                    }
                    false
                }) =>
            {
                return true;
            }
            _ => {}
        }
        false
    }

    fn is_dirty(&self) -> bool {
        self.dirty || !self.initialised
    }

    fn set_dirty(&mut self, value: bool) {
        self.dirty = value;
    }

    fn shortcuts(&self, context: &Context) -> ShortcutMaps {
        let mut ret: ShortcutMaps = Default::default();
        ret.insert(Shortcuts::PAGER, context.pager_shortcuts(None));
        ret.insert(Shortcuts::GENERAL, context.general_shortcuts(None));
        ret
    }

    fn id(&self) -> ComponentId {
        self.id
    }

    fn kill(&mut self, uuid: ComponentId, context: &mut Context) {
        if self.id != uuid {
            return;
        }

        context
            .replies
            .push_back(UIEvent::Action(Action::Tab(TabAction::Kill(uuid))));
    }
}
