// Copyright (c) Microsoft Corporation.
// Licensed under the MIT License.

mod apperr;
mod documents;
mod draw_editor;
mod draw_filepicker;
mod draw_menubar;
mod draw_statusbar;
mod localization;
mod settings;
mod state;

use std::path::Path;
use std::time::{Duration, Instant};
use std::{env, process};

use draw_editor::*;
use draw_filepicker::*;
use draw_menubar::*;
use draw_statusbar::*;
use edit::arena::{self, Arena, arena_format, scratch_arena};
use edit::collections::{BString, BVec};
use edit::framebuffer::{self, IndexedColor};
use edit::helpers::*;
use edit::input::{self, kbmod, vk};
use edit::oklab::StraightRgba;
use edit::tui::*;
use edit::unicode::sanitize_control_chars;
use edit::vt::{self, Token};
use edit::{base64, path, sys, unicode};
use localization::*;
use state::*;

use crate::settings::Settings;

#[cfg(target_pointer_width = "32")]
const SCRATCH_ARENA_CAPACITY: usize = 128 * MEBI;
#[cfg(target_pointer_width = "64")]
const SCRATCH_ARENA_CAPACITY: usize = 512 * MEBI;

// NOTE: Before our main() gets called, Rust initializes its stdlib. This pulls in the entire
// std::io::{stdin, stdout, stderr} machinery, and probably some more, which amounts to about 20KB.
// It can technically be avoided nowadays with `#![no_main]`. Maybe a fun project for later? :)
fn main() -> process::ExitCode {
    if cfg!(debug_assertions) {
        let hook = std::panic::take_hook();
        std::panic::set_hook(Box::new(move |info| {
            drop(RestoreModes);
            drop(sys::Deinit);
            hook(info);
        }));
    }

    match run() {
        Ok(()) => process::ExitCode::SUCCESS,
        Err(err) => {
            sys::write_stdout(&format!("{}\n", FormatApperr::from(err)));
            process::ExitCode::FAILURE
        }
    }
}

fn run() -> apperr::Result<()> {
    // Init `sys` first, as everything else may depend on its functionality (IO, function pointers, etc.).
    let _sys_deinit = sys::init()?;
    // Next init `arena`, so that `scratch_arena` works. `loc` depends on it.
    arena::init(SCRATCH_ARENA_CAPACITY)?;
    // Init the `loc` module, so that error messages are localized.
    localization::init();

    let mut state = State::new()?;

    // Load settings so user file associations are ready when opening files passed as args
    if let Err(err) = Settings::reload() {
        state.add_error(err);
    }

    if handle_args(&mut state)? {
        return Ok(());
    }

    handle_stdin(&mut state)?;

    let mut vt_parser = vt::Parser::new();
    let mut input_parser = input::Parser::new();
    let mut tui = Tui::new()?;

    // Switch the terminal to raw mode which prevents the user from pressing Ctrl+C.
    // `handle_args` may want to print a help message (must not fail),
    // and reads files (may hang; should be cancelable with Ctrl+C).
    // As such, we call this after `handle_args`.
    let initial_size = sys::switch_modes()?;
    tui.set_size(initial_size);

    let _restore = setup_terminal(&mut tui, &mut state, &mut vt_parser);

    state.menubar_color_bg = tui.indexed(IndexedColor::Background).oklab_blend(tui.indexed_alpha(
        IndexedColor::BrightBlue,
        1,
        2,
    ));
    state.menubar_color_fg = tui.contrasted(state.menubar_color_bg);
    let floater_bg = tui
        .indexed_alpha(IndexedColor::Background, 2, 3)
        .oklab_blend(tui.indexed_alpha(IndexedColor::Foreground, 1, 3));
    let floater_fg = tui.contrasted(floater_bg);
    tui.setup_modifier_translations(ModifierTranslations {
        ctrl: loc(LocId::Ctrl),
        alt: loc(LocId::Alt),
        shift: loc(LocId::Shift),
    });
    tui.set_floater_default_bg(floater_bg);
    tui.set_floater_default_fg(floater_fg);
    tui.set_modal_default_bg(floater_bg);
    tui.set_modal_default_fg(floater_fg);

    #[cfg(feature = "debug-latency")]
    let mut last_latency_width = 0;

    let mut file_check = FileCheckDebounce::new();
    let mut file_watcher = sys::FileWatcher::default();

    loop {
        #[cfg(feature = "debug-latency")]
        let time_beg;
        #[cfg(feature = "debug-latency")]
        let mut passes;

        // Process a batch of input.
        let native_focus;
        {
            let scratch = scratch_arena(None);
            let file_timeout = file_check.timeout(Instant::now());
            let read_timeout = vt_parser.read_timeout().min(tui.read_timeout()).min(file_timeout);
            let watcher = file_check.wants_notifications().then_some(&mut file_watcher);
            let Some((resize, input, focus)) = sys::read_stdin(&scratch, read_timeout, watcher)
            else {
                break;
            };
            native_focus = focus;

            #[cfg(feature = "debug-latency")]
            {
                time_beg = std::time::Instant::now();
                passes = 0usize;
            }

            if let Some(size) = resize {
                draw(&mut tui, Some(input::Input::Resize(size)), &mut state);
                #[cfg(feature = "debug-latency")]
                {
                    passes += 1;
                }
            }

            let vt_iter = vt_parser.parse(&input);
            let mut input_iter = input_parser.parse(vt_iter);

            while {
                let input = input_iter.next();
                let more = input.is_some();
                draw(&mut tui, input, &mut state);

                #[cfg(feature = "debug-latency")]
                {
                    passes += 1;
                }

                more
            } {}
        }

        if let Some(focused) = input_parser.take_focus_change().or(native_focus) {
            file_check.set_focus(focused, Instant::now());
        }
        // This must come before the check below, or else we may miss changes in between.
        if file_watcher.take_changed()
            | (file_check.focused && file_watcher.sync(state.documents.paths()))
        {
            file_check.notify(Instant::now());
        }
        if file_check.is_due(Instant::now()) {
            let mut changed = false;
            for (path, result) in state.documents.check_for_changes() {
                match result {
                    Ok(documents::DiskChange::Reloaded) => changed = true,
                    Ok(documents::DiskChange::Conflict) => {
                        state.external_change_warnings.push_back(path);
                        changed = true;
                    }
                    Err(err) => {
                        state.add_error(err);
                        changed = true;
                    }
                    Ok(documents::DiskChange::None) => {}
                }
            }
            file_check.checked(Instant::now(), state.documents.has_pending_reloads());
            if changed {
                draw(&mut tui, None, &mut state);
            }
        }

        // Continue rendering until the layout has settled.
        // This can take >1 frame, if the input focus is tossed between different controls.
        while tui.needs_settling() {
            draw(&mut tui, None, &mut state);

            #[cfg(feature = "debug-latency")]
            {
                passes += 1;
            }
        }

        if state.exit {
            break;
        }

        // Render the UI and write it to the terminal.
        {
            let scratch = scratch_arena(None);
            let mut output = tui.render(&scratch);

            write_terminal_title(&scratch, &mut output, &mut state);

            if state.osc_clipboard_sync {
                write_osc_clipboard(&scratch, &mut output, &mut tui, &mut state);
            }

            #[cfg(feature = "debug-latency")]
            {
                use edit::arena::arena_write_fmt;

                // Print the number of passes and latency in the top right corner.
                let time_end = std::time::Instant::now();
                let status = time_end - time_beg;

                let scratch_alt = scratch_arena(Some(&scratch));
                let status = arena_format!(
                    &*scratch_alt,
                    "{}P {}B {:.3}μs",
                    passes,
                    output.len(),
                    status.as_nanos() as f64 / 1000.0
                );

                // "μs" is 3 bytes and 2 columns.
                let cols = status.len() as edit::helpers::CoordType - 3 + 2;

                // Since the status may shrink and grow, we may have to overwrite the previous one with whitespace.
                let padding = (last_latency_width - cols).max(0);

                // If the `output` is already very large,
                // Rust may double the size during the write below.
                // Let's avoid that by reserving the needed size in advance.
                output.reserve_exact(&*scratch, 128);

                // To avoid moving the cursor, push and pop it onto the VT cursor stack.
                arena_write_fmt!(
                    &*scratch,
                    output,
                    "\x1b7\x1b[0;41;97m\x1b[1;{0}H{1:2$}{3}\x1b8",
                    tui.size().width - cols - padding + 1,
                    "",
                    padding as usize,
                    status
                );

                last_latency_width = cols;
            }

            sys::write_stdout(&output);
        }
    }

    Ok(())
}

/// Debounces checks for external file changes.
///
/// This is not a polling timer: Without a trigger, no check is scheduled and we never wake up.
/// Checks are triggered by [`sys::FileWatcher`], and by activating the terminal.
///
/// Notifications tell us that something has changed, but not that the writer is done.
/// They need to be debounced, because:
/// * Many programs truncate a file before writing it. If we reloaded it right away, we'd show
///   an empty or partial file and lose the cursor position. So, we wait until two checks in a row
///   yield the same file version. The second one needs a delay, as there may be no further
///   notification once the file is complete.
/// * Saving a file usually results in multiple notifications. On Windows, we also get them for
///   unrelated files in the same directory. This coalesces them into a single check.
///
/// Everything is paused while the terminal is unfocused.
/// Terminals without focus reporting are always considered focused.
struct FileCheckDebounce {
    focused: bool,
    next_check: Option<Instant>,
}

impl FileCheckDebounce {
    /// Delay between a notification and the check, and between the two checks for stability.
    const SETTLE: Duration = Duration::from_millis(100);

    fn new() -> Self {
        Self { focused: true, next_check: None }
    }

    fn set_focus(&mut self, focused: bool, now: Instant) {
        self.focused = focused;
        if focused {
            // Even if focus was lost and regained in a single input batch, check now.
            self.next_check = Some(now);
        }
    }

    /// Whether to listen for notifications. If a check is imminent anyway, there's no need to.
    /// This limits how often we wake up if there's a lot of activity in a directory.
    fn wants_notifications(&self) -> bool {
        self.focused && self.next_check.is_none()
    }

    fn notify(&mut self, now: Instant) {
        // Don't postpone checks, or else a constant stream of notifications would prevent them.
        self.next_check.get_or_insert(now + Self::SETTLE);
    }

    fn timeout(&self, now: Instant) -> Duration {
        match self.next_check {
            Some(next) if self.focused => next.saturating_duration_since(now),
            _ => Duration::MAX,
        }
    }

    fn is_due(&self, now: Instant) -> bool {
        self.focused && self.next_check.is_some_and(|next| now >= next)
    }

    fn checked(&mut self, now: Instant, pending: bool) {
        self.next_check = pending.then(|| now + Self::SETTLE);
    }
}

// Returns true if the application should exit early.
fn handle_args(state: &mut State) -> apperr::Result<bool> {
    let scratch = scratch_arena(None);
    let mut paths = BVec::empty();
    let cwd = env::current_dir()?;
    let mut dir = None;
    let mut parse_args = true;
    let mut goto_next = false;

    // The best CLI argument parser in the world.
    for arg in env::args_os().skip(1) {
        if parse_args {
            if arg == "--" {
                parse_args = false;
                goto_next = false;
                continue;
            }
            if arg == "-" {
                paths.clear();
                break;
            }
            if arg == "-g" || arg == "--goto" {
                goto_next = true;
                continue;
            }
            if arg == "-h" || arg == "--help" || (cfg!(windows) && arg == "/?") {
                print_help();
                return Ok(true);
            }
            if arg == "-v" || arg == "--version" {
                print_version();
                return Ok(true);
            }
        }

        let (arg, goto) = if goto_next {
            goto_next = false;
            documents::parse_filename_goto(Path::new(&arg))
        } else {
            (Path::new(&arg), None)
        };

        let p = cwd.join(arg);
        let p = path::normalize(&p);
        if p.is_dir() {
            state.wants_file_picker = StateFilePicker::Open;
            dir = Some(p);
        } else {
            paths.push(&*scratch, (p, goto));
        }
    }

    for (p, goto) in &paths {
        let doc = state.documents.add_file_path(p)?;
        if let Some(goto) = goto {
            doc.cursor_move_to_goto(*goto);
        }
    }

    if dir.is_none()
        && let Some(parent) = paths.last().and_then(|(p, _)| p.parent())
    {
        dir = Some(parent.to_path_buf());
    }

    state.file_picker_pending_dir = DisplayablePathBuf::from_path(dir.unwrap_or(cwd));
    Ok(false)
}

// Read any redirected (piped) stdin into a new document.
// This doubles as a stdin handle validation. We do this after `handle_args`
// (may exit early) and before `switch_modes` (needs a console stdin).
fn handle_stdin(state: &mut State) -> apperr::Result<()> {
    if let Some(mut file) = sys::reopen_stdin_if_redirected()? {
        let doc = state.documents.add_untitled()?;
        let mut tb = doc.view.buffer.borrow_mut();
        tb.read_file(&mut file, None)?;
        tb.mark_as_dirty();
    } else if state.documents.len() == 0 {
        // No files were passed, and stdin is not redirected.
        state.documents.add_untitled()?;
    }
    Ok(())
}

fn print_help() {
    sys::write_stdout(concat!(
        "Usage: edit [OPTIONS] [FILE]...\n",
        "Options:\n",
        "    -g, --goto <FILE:LINE[:CHARACTER]>    Open a file at the specified line and character position\n",
        "    -h, --help                            Print this help message\n",
        "    -v, --version                         Print the version number\n",
        "\n"
    ));
}

fn print_version() {
    sys::write_stdout(concat!("edit version ", env!("CARGO_PKG_VERSION"), "\n"));
}

fn draw(tui: &mut Tui, input: Option<input::Input>, state: &mut State) {
    let ctx = &mut tui.create_context(input);

    draw_menubar(ctx, state);
    draw_editor(ctx, state);
    draw_statusbar(ctx, state);

    // While the document is being saved via the file picker, or while asking
    // about external changes, hide the unsaved changes dialog.
    if state.wants_close
        && state.wants_file_picker == StateFilePicker::None
        && !state.wants_overwrite_external
        && state.external_change_warnings.is_empty()
    {
        draw_handle_wants_close(ctx, state);
    }
    if state.wants_exit {
        draw_handle_wants_exit(ctx, state);
    }
    if state.wants_goto {
        draw_goto_menu(ctx, state);
    }
    if state.wants_file_picker != StateFilePicker::None {
        draw_file_picker(ctx, state);
    }
    if state.wants_save {
        draw_handle_save(ctx, state);
    }
    if state.wants_overwrite_external {
        draw_handle_overwrite_external(ctx, state);
    } else if !state.external_change_warnings.is_empty() {
        draw_handle_external_change_warning(ctx, state);
    }
    if state.wants_language_picker {
        draw_dialog_language_change(ctx, state);
    }
    if state.wants_encoding_change != StateEncodingChange::None {
        draw_dialog_encoding_change(ctx, state);
    }
    if state.wants_go_to_file {
        draw_go_to_file(ctx, state);
    }
    if state.wants_about {
        draw_dialog_about(ctx, state);
    }
    if ctx.clipboard_ref().wants_host_sync() {
        draw_handle_clipboard_change(ctx, state);
    }
    if state.error_log_count != 0 {
        draw_error_log(ctx, state);
    }

    if let Some(key) = ctx.keyboard_input() {
        // Shortcuts that are not handled as part of the textarea, etc.

        if key == kbmod::CTRL | vk::N {
            draw_add_untitled_document(ctx, state);
        } else if key == kbmod::CTRL | vk::O {
            state.wants_file_picker = StateFilePicker::Open;
        } else if key == kbmod::CTRL | vk::S {
            state.wants_save = true;
        } else if key == kbmod::CTRL_SHIFT | vk::S {
            state.wants_file_picker = StateFilePicker::SaveAs;
        } else if key == kbmod::CTRL | vk::W {
            state.wants_close = true;
        } else if key == kbmod::CTRL | vk::P {
            state.wants_go_to_file = true;
        } else if key == kbmod::CTRL | vk::Q {
            state.wants_exit = true;
        } else if key == kbmod::CTRL | vk::G {
            state.wants_goto = true;
        } else if key == kbmod::CTRL | vk::F && state.wants_search.kind != StateSearchKind::Disabled
        {
            state.wants_search.kind = StateSearchKind::Search;
            state.wants_search.focus = true;
        } else if key == kbmod::CTRL | vk::R && state.wants_search.kind != StateSearchKind::Disabled
        {
            state.wants_search.kind = StateSearchKind::Replace;
            state.wants_search.focus = true;
        } else if key == vk::F3 {
            search_execute(ctx, state, SearchAction::Search);
        } else {
            return;
        }

        // All of the above shortcuts happen to require a rerender.
        ctx.needs_rerender();
        ctx.set_input_consumed();
    }
}

fn draw_handle_wants_exit(_ctx: &mut Context, state: &mut State) {
    while let Some(doc) = state.documents.active() {
        if doc.view.buffer.borrow().is_dirty() {
            state.wants_close = true;
            return;
        }
        state.documents.remove_active();
    }

    if state.documents.len() == 0 {
        state.exit = true;
    }
}

fn write_terminal_title<'a>(arena: &'a Arena, output: &mut BString<'a>, state: &mut State) {
    let (filename, dirty) = state
        .documents
        .active()
        .map_or(("", false), |d| (&d.filename, d.view.buffer.borrow().is_dirty()));

    if filename == state.osc_title_file_status.filename
        && dirty == state.osc_title_file_status.dirty
    {
        return;
    }

    output.push_str(arena, "\x1b]0;");
    if !filename.is_empty() {
        if dirty {
            output.push_str(arena, "● ");
        }
        let scratch = scratch_arena(Some(arena));
        let sanitized = sanitize_control_chars(&scratch, filename);
        output.push_str(arena, &sanitized);
        output.push_str(arena, " - ");
    }
    output.push_str(arena, "edit\x1b\\");

    state.osc_title_file_status.filename = filename.to_string();
    state.osc_title_file_status.dirty = dirty;
}

const LARGE_CLIPBOARD_THRESHOLD: usize = 128 * KIBI;

fn draw_handle_clipboard_change(ctx: &mut Context, state: &mut State) {
    let data_len = ctx.clipboard_ref().read().len();

    if state.osc_clipboard_always_send || data_len < LARGE_CLIPBOARD_THRESHOLD {
        ctx.clipboard_mut().mark_as_synchronized();
        state.osc_clipboard_sync = true;
        return;
    }

    let over_limit = data_len >= SCRATCH_ARENA_CAPACITY / 4;
    let mut done = None;

    ctx.modal_begin("warning", loc(LocId::WarningDialogTitle));
    {
        ctx.block_begin("description");
        ctx.attr_padding(Rect::three(1, 2, 1));

        if over_limit {
            ctx.label("line1", loc(LocId::LargeClipboardWarningLine1));
            ctx.attr_position(Position::Center);
            ctx.label("line2", loc(LocId::SuperLargeClipboardWarning));
            ctx.attr_position(Position::Center);
        } else {
            let label2 = {
                let template = loc(LocId::LargeClipboardWarningLine2);
                let size = arena_format!(ctx.arena(), "{}", MetricFormatter(data_len));

                let mut label = BString::empty();
                label.reserve(ctx.arena(), template.len() + size.len());
                label.push_str(ctx.arena(), template);
                label.replace_once_in_place(ctx.arena(), "{size}", &size);
                label
            };

            ctx.label("line1", loc(LocId::LargeClipboardWarningLine1));
            ctx.attr_position(Position::Center);
            ctx.label("line2", &label2);
            ctx.attr_position(Position::Center);
            ctx.label("line3", loc(LocId::LargeClipboardWarningLine3));
            ctx.attr_position(Position::Center);
        }
        ctx.block_end();

        ctx.table_begin("choices");
        ctx.inherit_focus();
        ctx.attr_padding(Rect::three(0, 2, 1));
        ctx.attr_position(Position::Center);
        ctx.table_set_cell_gap(Size { width: 2, height: 0 });
        {
            ctx.table_next_row();
            ctx.inherit_focus();

            if over_limit {
                if ctx.button("ok", loc(LocId::Ok), ButtonStyle::default()) {
                    done = Some(true);
                }
                ctx.inherit_focus();
            } else {
                if ctx.button("always", loc(LocId::Always), ButtonStyle::default()) {
                    state.osc_clipboard_always_send = true;
                    done = Some(true);
                }

                if ctx.button("yes", loc(LocId::Yes), ButtonStyle::default()) {
                    done = Some(true);
                }
                if data_len < 10 * LARGE_CLIPBOARD_THRESHOLD {
                    ctx.inherit_focus();
                }

                if ctx.button("no", loc(LocId::No), ButtonStyle::default()) {
                    done = Some(false);
                }
                if data_len >= 10 * LARGE_CLIPBOARD_THRESHOLD {
                    ctx.inherit_focus();
                }
            }
        }
        ctx.table_end();
    }
    if ctx.modal_end() {
        done = Some(false);
    }

    if let Some(sync) = done {
        state.osc_clipboard_sync = sync;
        ctx.clipboard_mut().mark_as_synchronized();
        ctx.needs_rerender();
    }
}

#[cold]
fn write_osc_clipboard<'a>(
    arena: &'a Arena,
    output: &mut BString<'a>,
    tui: &mut Tui,
    state: &mut State,
) {
    let clipboard = tui.clipboard_mut();
    let data = clipboard.read();

    if !data.is_empty() {
        // Rust doubles the size of a string when it needs to grow it.
        // If `data` is *really* large, this may then double
        // the size of the `output` from e.g. 100MB to 200MB. Not good.
        // We can avoid that by reserving the needed size in advance.
        output.reserve_exact(arena, base64::encode_len(data.len()) + 16);
        output.push_str(arena, "\x1b]52;c;");
        base64::encode(arena, output, data);
        output.push_str(arena, "\x1b\\");
    }

    state.osc_clipboard_sync = false;
}

struct RestoreModes;

impl Drop for RestoreModes {
    fn drop(&mut self) {
        // Same as in the beginning but in the reverse order.
        // It also includes DECSCUSR 0 to reset the cursor style and DECTCEM to show the cursor.
        // We specifically don't reset mode 1036, because most applications expect it to be set nowadays.
        sys::write_stdout("\x1b[0 q\x1b[?25h\x1b]0;\x07\x1b[?1002;1004;1006;2004l\x1b[?1049l");
    }
}

fn setup_terminal(tui: &mut Tui, state: &mut State, vt_parser: &mut vt::Parser) -> RestoreModes {
    sys::write_stdout(concat!(
        // 1049: Alternative Screen Buffer
        //   I put the ASB switch in the beginning, just in case the terminal performs
        //   some additional state tracking beyond the modes we enable/disable.
        // 1002: Cell Motion Mouse Tracking
        // 1004: Focus In/Out Events (CSI I / CSI O)
        // 1006: SGR Mouse Mode
        // 2004: Bracketed Paste Mode
        // 1036: Xterm: "meta sends escape" (Alt keypresses should be encoded with ESC + char)
        "\x1b[?1049h\x1b[?1002;1004;1006;2004h\x1b[?1036h",
        // OSC 4 color table requests for indices 0 through 15 (base colors).
        "\x1b]4;0;?;1;?;2;?;3;?;4;?;5;?;6;?;7;?\x07",
        "\x1b]4;8;?;9;?;10;?;11;?;12;?;13;?;14;?;15;?\x07",
        // OSC 10 and 11 queries for the current foreground and background colors.
        "\x1b]10;?\x07\x1b]11;?\x07",
        // Test whether ambiguous width characters are two columns wide.
        // We use "…", because it's the most common ambiguous width character we use,
        // and the old Windows conhost doesn't actually use wcwidth, it measures the
        // actual display width of the character and assigns it columns accordingly.
        // We detect it by writing the character and asking for the cursor position.
        "\r…\x1b[6n",
        // CSI c reports the terminal capabilities.
        // It also helps us to detect the end of the responses, because not all
        // terminals support the OSC queries, but all of them support CSI c.
        "\x1b[c",
    ));

    let mut done = false;
    let mut osc_buffer = String::new();
    let mut indexed_colors = framebuffer::DEFAULT_THEME;
    let mut color_responses = 0;
    let mut ambiguous_width = 1;

    while !done {
        let scratch = scratch_arena(None);

        // We explicitly set a high read timeout, because we're not
        // waiting for user keyboard input. If we encounter a lone ESC,
        // it's unlikely to be from a ESC keypress, but rather from a VT sequence.
        let Some((resize, input, _)) = sys::read_stdin(&scratch, Duration::from_secs(3), None)
        else {
            break;
        };

        if let Some(size) = resize {
            tui.set_size(size);
        }

        let mut vt_stream = vt_parser.parse(&input);
        while let Some(token) = vt_stream.next() {
            match token {
                Token::Csi(csi) => match csi.final_byte {
                    'c' => done = true,
                    // CPR (Cursor Position Report) response.
                    'R' => ambiguous_width = csi.params[1] as CoordType - 1,
                    _ => {}
                },
                Token::Osc { mut data, partial } => {
                    if partial {
                        osc_buffer.push_str(data);
                        continue;
                    }
                    if !osc_buffer.is_empty() {
                        osc_buffer.push_str(data);
                        data = &osc_buffer;
                    }

                    let mut splits = data.split_terminator(';');

                    let color = match splits.next().unwrap_or("") {
                        // The response is `4;<color>;rgb:<r>/<g>/<b>`.
                        "4" => match splits.next().unwrap_or("").parse::<usize>() {
                            Ok(val) if val < 16 => &mut indexed_colors[val],
                            _ => continue,
                        },
                        // The response is `10;rgb:<r>/<g>/<b>`.
                        "10" => &mut indexed_colors[IndexedColor::Foreground as usize],
                        // The response is `11;rgb:<r>/<g>/<b>`.
                        "11" => &mut indexed_colors[IndexedColor::Background as usize],
                        _ => continue,
                    };

                    let color_param = splits.next().unwrap_or("");
                    if !color_param.starts_with("rgb:") {
                        continue;
                    }

                    let mut iter = color_param[4..].split_terminator('/');
                    let rgb_parts = [(); 3].map(|_| iter.next().unwrap_or("0"));
                    let mut rgb = 0;

                    for part in rgb_parts {
                        if part.len() == 2 || part.len() == 4 {
                            let Ok(mut val) = usize::from_str_radix(part, 16) else {
                                continue;
                            };
                            if part.len() == 4 {
                                // Round from 16 bits to 8 bits.
                                val = (val * 0xff + 0x7fff) / 0xffff;
                            }
                            rgb = (rgb << 8) | (val as u32);
                        }
                    }

                    *color = StraightRgba::from_rgba(rgb << 8 | 0xff);
                    color_responses += 1;
                    osc_buffer.clear();
                }
                _ => {}
            }
        }
    }

    if ambiguous_width == 2 {
        unicode::setup_ambiguous_width(2);
        // The text buffer cursor caches the visual column, which
        // may change if ambiguous width characters are now wide.
        state.documents.reflow_all();
    }

    if color_responses == indexed_colors.len() {
        tui.setup_indexed_colors(indexed_colors);
    }

    RestoreModes
}

#[cfg(test)]
mod tests {
    use super::*;

    const SETTLE: Duration = FileCheckDebounce::SETTLE;

    #[test]
    fn checks_only_when_focused_and_rechecks_immediately_on_activation() {
        let now = Instant::now();
        let mut debounce = FileCheckDebounce::new();

        debounce.notify(now);
        debounce.set_focus(false, now);
        assert_eq!(debounce.timeout(now + SETTLE), Duration::MAX);
        assert!(!debounce.is_due(now + SETTLE));
        assert!(!debounce.wants_notifications());

        let activated = now + SETTLE * 10;
        debounce.set_focus(true, activated);
        assert_eq!(debounce.timeout(activated), Duration::ZERO);
        assert!(debounce.is_due(activated));
    }

    #[test]
    fn checks_only_when_notified() {
        let now = Instant::now();
        let mut debounce = FileCheckDebounce::new();
        // No polling.
        assert_eq!(debounce.timeout(now), Duration::MAX);
        assert!(debounce.wants_notifications());

        debounce.notify(now);
        assert_eq!(debounce.timeout(now), SETTLE);
        assert!(!debounce.wants_notifications());
        debounce.notify(now + SETTLE / 2);
        assert!(debounce.is_due(now + SETTLE));

        // Once more, to see if the file is stable, and then never again.
        debounce.checked(now, true);
        assert_eq!(debounce.timeout(now), SETTLE);
        debounce.checked(now, false);
        assert_eq!(debounce.timeout(now), Duration::MAX);
        assert!(debounce.wants_notifications());
    }
}
