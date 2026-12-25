// Copyright (c) Microsoft Corporation.
// Licensed under the MIT License.

use edit::framebuffer::IndexedColor;
use edit::helpers::*;
use edit::icu;
use edit::input::{kbmod, vk};
use edit::tui::*;
use edit::unicode::MeasurementConfig;

use crate::localization::*;
use crate::state::*;

pub fn draw_editor(ctx: &mut Context, state: &mut State) {
    if !matches!(state.wants_search.kind, StateSearchKind::Hidden | StateSearchKind::Disabled) {
        draw_search(ctx, state);
    }

    let size = ctx.size();
    // TODO: The layout code should be able to just figure out the height on its own.
    let height_reduction = match state.wants_search.kind {
        StateSearchKind::Search => 4,
        StateSearchKind::Replace => 5,
        _ => 2,
    };

    if let Some(doc) = state.documents.active() {
        ctx.textarea("textarea", doc.view.clone());
        ctx.inherit_focus();
    } else {
        ctx.block_begin("empty");
        ctx.block_end();
    }

    ctx.attr_intrinsic_size(Size { width: 0, height: size.height - height_reduction });
}

fn draw_search(ctx: &mut Context, state: &mut State) {
    if let Err(err) = icu::init() {
        error_log_add(ctx, state, err.into());
        state.wants_search.kind = StateSearchKind::Disabled;
        return;
    }

    let Some(doc) = state.documents.active() else {
        state.wants_search.kind = StateSearchKind::Hidden;
        return;
    };

    let mut action = None;
    let mut focus = StateSearchKind::Hidden;

    if state.wants_search.focus {
        state.wants_search.focus = false;
        focus = StateSearchKind::Search;

        // If the selection is empty, focus the search input field.
        // Otherwise, focus the replace input field, if it exists.
        if let Some(selection) = doc.view.buffer.borrow_mut().extract_user_selection(false) {
            state.search_needle = string_from_utf8_lossy_owned(selection);
            focus = state.wants_search.kind;
        }
    }

    ctx.block_begin("search");
    ctx.attr_focus_well();
    ctx.attr_background_rgba(ctx.indexed(IndexedColor::White));
    ctx.attr_foreground_rgba(ctx.indexed(IndexedColor::Black));
    {
        if ctx.contains_focus() && ctx.consume_shortcut(vk::ESCAPE) {
            state.wants_search.kind = StateSearchKind::Hidden;
        }

        ctx.table_begin("needle");
        ctx.table_set_cell_gap(Size { width: 1, height: 0 });
        {
            {
                ctx.table_next_row();
                ctx.label("label", loc(LocId::SearchNeedleLabel));

                if ctx.editline("needle", &mut state.search_needle) {
                    action = Some(SearchAction::Search);
                }
                if !state.search_success {
                    ctx.attr_background_rgba(ctx.indexed(IndexedColor::Red));
                    ctx.attr_foreground_rgba(ctx.indexed(IndexedColor::BrightWhite));
                }
                ctx.attr_intrinsic_size(Size { width: COORD_TYPE_SAFE_MAX, height: 1 });
                if focus == StateSearchKind::Search {
                    ctx.steal_focus();
                }
                if ctx.is_focused() && ctx.consume_shortcut(vk::RETURN) {
                    action = Some(SearchAction::Search);
                }
            }

            if state.wants_search.kind == StateSearchKind::Replace {
                ctx.table_next_row();
                ctx.label("label", loc(LocId::SearchReplacementLabel));

                ctx.editline("replacement", &mut state.search_replacement);
                ctx.attr_intrinsic_size(Size { width: COORD_TYPE_SAFE_MAX, height: 1 });
                if focus == StateSearchKind::Replace {
                    ctx.steal_focus();
                }
                if ctx.is_focused() {
                    if ctx.consume_shortcut(vk::RETURN) {
                        action = Some(SearchAction::Replace);
                    } else if ctx.consume_shortcut(kbmod::CTRL_ALT | vk::RETURN) {
                        action = Some(SearchAction::ReplaceAll);
                    }
                }
            }
        }
        ctx.table_end();

        ctx.table_begin("options");
        ctx.table_set_cell_gap(Size { width: 2, height: 0 });
        {
            let mut change = false;
            let mut change_action = Some(SearchAction::Search);

            ctx.table_next_row();

            change |= ctx.checkbox(
                "match-case",
                loc(LocId::SearchMatchCase),
                &mut state.search_options.match_case,
            );
            change |= ctx.checkbox(
                "whole-word",
                loc(LocId::SearchWholeWord),
                &mut state.search_options.whole_word,
            );
            change |= ctx.checkbox(
                "use-regex",
                loc(LocId::SearchUseRegex),
                &mut state.search_options.use_regex,
            );
            if state.wants_search.kind == StateSearchKind::Replace
                && ctx.button("replace-all", loc(LocId::SearchReplaceAll), ButtonStyle::default())
            {
                change = true;
                change_action = Some(SearchAction::ReplaceAll);
            }
            if ctx.button("close", loc(LocId::SearchClose), ButtonStyle::default()) {
                state.wants_search.kind = StateSearchKind::Hidden;
            }

            if change {
                action = change_action;
            }
        }
        ctx.table_end();
    }
    ctx.block_end();

    if let Some(action) = action {
        search_execute(ctx, state, action);
    }
}

pub enum SearchAction {
    Search,
    Replace,
    ReplaceAll,
}

pub fn search_execute(ctx: &mut Context, state: &mut State, action: SearchAction) {
    let Some(doc) = state.documents.active_mut() else {
        return;
    };

    state.search_success = match action {
        SearchAction::Search => {
            doc.view.buffer.borrow_mut().find_and_select(&state.search_needle, state.search_options)
        }
        SearchAction::Replace => doc.view.buffer.borrow_mut().find_and_replace(
            &state.search_needle,
            state.search_options,
            state.search_replacement.as_bytes(),
        ),
        SearchAction::ReplaceAll => doc.view.buffer.borrow_mut().find_and_replace_all(
            &state.search_needle,
            state.search_options,
            state.search_replacement.as_bytes(),
        ),
    }
    .is_ok();

    ctx.needs_rerender();
}

pub fn draw_handle_save(ctx: &mut Context, state: &mut State) {
    if let Some(doc) = state.documents.active_mut() {
        if doc.path.is_some() {
            match doc.disk_differs() {
                Ok(true) => {
                    state.wants_overwrite_external = true;
                    state.wants_save = false;
                    ctx.needs_rerender();
                    return;
                }
                res => {
                    if let Err(err) = res.map_err(Into::into).and_then(|_| doc.save(None)) {
                        error_log_add(ctx, state, err);
                        // Don't keep trying to close the document (or exit) if it couldn't be saved.
                        state.wants_exit = false;
                        state.wants_close = false;
                    }
                }
            }
        } else {
            // No path? Show the file picker.
            state.wants_file_picker = StateFilePicker::SaveAs;
            state.wants_save = false;
            ctx.needs_rerender();
        }
    }

    state.wants_save = false;
}

pub fn draw_handle_overwrite_external(ctx: &mut Context, state: &mut State) {
    ctx.modal_begin("external-change", loc(LocId::WarningDialogTitle));
    ctx.attr_background_rgba(ctx.indexed(IndexedColor::Yellow));
    ctx.attr_foreground_rgba(ctx.indexed(IndexedColor::Black));
    // NOTE: This refers to the last node, so it must come before adding any children.
    let contains_focus = ctx.contains_focus();
    draw_wrapped_warning(ctx, "description", loc(LocId::ExternalOverwriteDescription));
    ctx.attr_padding(Rect::three(1, 2, 1));
    ctx.table_begin("choices");
    ctx.inherit_focus();
    ctx.attr_position(Position::Center);
    ctx.table_set_cell_gap(Size { width: 2, height: 0 });
    ctx.table_next_row();
    ctx.inherit_focus();
    let mut overwrite = ctx.button("yes", loc(LocId::Yes), ButtonStyle::default());
    ctx.inherit_focus();
    let mut cancel = ctx.button("no", loc(LocId::No), ButtonStyle::default());
    if contains_focus {
        overwrite |= ctx.consume_shortcut(vk::Y);
        cancel |= ctx.consume_shortcut(vk::N);
    }
    ctx.table_end();
    let closed = ctx.modal_end();
    if !(overwrite || cancel || closed) {
        return;
    }

    let mut saved = false;
    if overwrite && let Some(doc) = state.documents.active_mut() {
        match doc.save_overwriting() {
            Ok(()) => {
                saved = true;
                // This also resolved the conflict, if we haven't shown the warning for it yet.
                state.external_change_warnings.retain(|path| doc.path.as_ref() != Some(path));
            }
            Err(err) => error_log_add(ctx, state, err),
        }
    }
    if !saved {
        // Same as when cancelling the file picker: Don't close the document (or exit).
        state.wants_exit = false;
        state.wants_close = false;
    }
    state.wants_overwrite_external = false;
    ctx.needs_rerender();
}

/// Split at display columns, including wide glyphs and explicit line breaks.
fn warning_lines(text: &str, width: CoordType) -> Vec<&str> {
    let mut lines = Vec::new();
    let mut start = 0;
    while start < text.len() {
        let remaining = &text[start..];
        let bytes = remaining.as_bytes();
        let mut measure = MeasurementConfig::new(&bytes);
        let mut end = text.len();
        for (off, ch) in remaining.char_indices() {
            if ch == '\n' {
                end = start + off;
                break;
            }
            if measure.goto_offset(off + ch.len_utf8()).column > width && off != 0 {
                end = start + off;
                break;
            }
        }
        lines.push(&text[start..end]);
        start = end + usize::from(text.as_bytes().get(end) == Some(&b'\n'));
    }
    lines
}

fn draw_wrapped_warning(ctx: &mut Context, block: &'static str, text: &str) {
    let width = (ctx.size().width - 8).max(1);
    ctx.block_begin(block);
    for (line, segment) in warning_lines(text, width).into_iter().enumerate() {
        ctx.next_block_id_mixin(line as u64);
        ctx.label("line", segment);
    }
    ctx.block_end();
}

pub fn draw_handle_external_change_warning(ctx: &mut Context, state: &mut State) {
    let Some(path) = state.external_change_warnings.front() else { return };
    ctx.modal_begin("external-warning", loc(LocId::WarningDialogTitle));
    ctx.attr_background_rgba(ctx.indexed(IndexedColor::Yellow));
    ctx.attr_foreground_rgba(ctx.indexed(IndexedColor::Black));
    // NOTE: This refers to the last node, so it must come before adding any children.
    let contains_focus = ctx.contains_focus();
    draw_wrapped_warning(ctx, "path", &path.to_string_lossy());
    draw_wrapped_warning(ctx, "description", loc(LocId::ExternalChangeDescription));
    ctx.table_begin("choices");
    ctx.inherit_focus();
    ctx.attr_position(Position::Center);
    ctx.table_set_cell_gap(Size { width: 2, height: 0 });
    ctx.table_next_row();
    ctx.inherit_focus();
    let mut keep = ctx.button("keep", loc(LocId::ExternalKeepChanges), ButtonStyle::default());
    ctx.inherit_focus();
    let mut reopen = ctx.button("reopen", loc(LocId::ExternalReopen), ButtonStyle::default());
    if contains_focus {
        keep |= ctx.consume_shortcut(vk::K);
        reopen |= ctx.consume_shortcut(vk::R);
    }
    ctx.table_end();
    keep |= ctx.modal_end();

    if keep || reopen {
        if reopen {
            let result = state.documents.reopen_path(path);
            if let Err(err) = result {
                error_log_add(ctx, state, err);
            }
        }
        state.external_change_warnings.pop_front();
        ctx.needs_rerender();
    }
}

pub fn draw_handle_wants_close(ctx: &mut Context, state: &mut State) {
    let Some(doc) = state.documents.active() else {
        state.wants_close = false;
        return;
    };

    if !doc.view.buffer.borrow().is_dirty() {
        state.documents.remove_active();
        state.wants_close = false;
        ctx.needs_rerender();
        return;
    }

    enum Action {
        None,
        Save,
        Discard,
        Cancel,
    }
    let mut action = Action::None;

    ctx.modal_begin("unsaved-changes", loc(LocId::UnsavedChangesDialogTitle));
    ctx.attr_background_rgba(ctx.indexed(IndexedColor::Red));
    ctx.attr_foreground_rgba(ctx.indexed(IndexedColor::BrightWhite));
    {
        let contains_focus = ctx.contains_focus();

        ctx.label("description", loc(LocId::UnsavedChangesDialogDescription));
        ctx.attr_padding(Rect::three(1, 2, 1));

        ctx.table_begin("choices");
        ctx.inherit_focus();
        ctx.attr_padding(Rect::three(0, 2, 1));
        ctx.attr_position(Position::Center);
        ctx.table_set_cell_gap(Size { width: 2, height: 0 });
        {
            ctx.table_next_row();
            ctx.inherit_focus();

            if ctx.button(
                "yes",
                loc(LocId::UnsavedChangesDialogYes),
                ButtonStyle::default().accelerator('S'),
            ) {
                action = Action::Save;
            }
            ctx.inherit_focus();
            if ctx.button(
                "no",
                loc(LocId::UnsavedChangesDialogNo),
                ButtonStyle::default().accelerator('N'),
            ) {
                action = Action::Discard;
            }
            if ctx.button("cancel", loc(LocId::Cancel), ButtonStyle::default()) {
                action = Action::Cancel;
            }

            // Handle accelerator shortcuts
            if contains_focus {
                if ctx.consume_shortcut(vk::S) {
                    action = Action::Save;
                } else if ctx.consume_shortcut(vk::N) {
                    action = Action::Discard;
                }
            }
        }
        ctx.table_end();
    }
    if ctx.modal_end() {
        action = Action::Cancel;
    }

    match action {
        Action::None => return,
        Action::Save => {
            state.wants_save = true;
        }
        Action::Discard => {
            state.documents.remove_active();
            state.wants_close = false;
        }
        Action::Cancel => {
            state.wants_exit = false;
            state.wants_close = false;
        }
    }

    ctx.needs_rerender();
}

pub fn draw_goto_menu(ctx: &mut Context, state: &mut State) {
    let mut done = false;

    if let Some(doc) = state.documents.active_mut() {
        ctx.modal_begin("goto", loc(LocId::FileGoto));
        {
            if ctx.editline("goto-line", &mut state.goto_target) {
                state.goto_invalid = false;
            }
            if state.goto_invalid {
                ctx.attr_background_rgba(ctx.indexed(IndexedColor::Red));
                ctx.attr_foreground_rgba(ctx.indexed(IndexedColor::BrightWhite));
            }

            ctx.attr_intrinsic_size(Size { width: 24, height: 1 });
            ctx.steal_focus();

            if ctx.consume_shortcut(vk::RETURN) {
                if let Some(goto) = validate_goto_point(&state.goto_target) {
                    doc.cursor_move_to_goto(goto);
                    doc.view.buffer.borrow_mut().make_cursor_visible();
                    done = true;
                } else {
                    state.goto_invalid = true;
                }
                ctx.needs_rerender();
            }
        }
        done |= ctx.modal_end();
    } else {
        done = true;
    }

    if done {
        state.wants_goto = false;
        state.goto_target.clear();
        state.goto_invalid = false;
        ctx.needs_rerender();
    }
}

fn validate_goto_point(line: &str) -> Option<Point> {
    let mut coords = [0; 2];
    let (y, x) = line.split_once(':').unwrap_or((line, "1"));
    // Using a loop here avoids 2 copies of the str->int code.
    // This makes the binary more compact.
    for (i, s) in [x, y].iter().enumerate() {
        coords[i] = s.parse::<CoordType>().ok()?;
    }
    // Counting backwards is only supported for lines.
    if coords[0] < 1 {
        return None;
    }
    Some(Point { x: coords[0], y: coords[1] })
}

#[cfg(test)]
mod tests {
    use super::warning_lines;

    #[test]
    fn wraps_wide_characters_and_long_words() {
        assert_eq!(warning_lines("Hello 世界!", 6), ["Hello ", "世界!"]);
        assert_eq!(warning_lines("abcdefgh", 3), ["abc", "def", "gh"]);
        assert_eq!(warning_lines("line one\nline two", 8), ["line one", "line two"]);
        assert_eq!(warning_lines("路径/文件", 4), ["路径", "/文", "件"]);
        assert_eq!(warning_lines("ab\n\ncd", 2), ["ab", "", "cd"]);
    }
}
