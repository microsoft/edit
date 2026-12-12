// Copyright (c) Microsoft Corporation.
// Licensed under the MIT License.

use std::borrow::Cow;
use std::cmp::Ordering;
use std::fs;
use std::path::{Path, PathBuf};

use edit::arena::scratch_arena;
use edit::collections::BVec;
use edit::framebuffer::IndexedColor;
use edit::helpers::*;
use edit::input::{kbmod, vk};
use edit::tui::*;
use edit::{icu, path};

use crate::apperr;
use crate::localization::*;
use crate::state::*;

pub fn draw_file_picker(ctx: &mut Context, state: &mut State) {
    // The save dialog is pre-filled with the current document filename.
    if state.wants_file_picker == StateFilePicker::SaveAs {
        state.wants_file_picker = StateFilePicker::SaveAsShown;

        if state.file_picker_pending_name.as_os_str().is_empty() {
            state.file_picker_pending_name =
                state.documents.active().map_or("Untitled.txt", |doc| doc.filename.as_str()).into();
        }
    }

    let width = (ctx.size().width - 20).max(10);
    let height = (ctx.size().height - 10).max(10);
    let mut doit = None;
    let mut done = false;

    ctx.modal_begin(
        "file-picker",
        if state.wants_file_picker == StateFilePicker::Open {
            loc(LocId::FileOpen)
        } else {
            loc(LocId::FileSaveAs)
        },
    );
    ctx.attr_intrinsic_size(Size { width, height });
    {
        let modal_active =
            state.file_picker_overwrite_warning.is_some() || state.file_picker_new_folder;
        let contains_focus = !modal_active && ctx.contains_focus();
        let mut activated = false;

        ctx.table_begin("path");
        ctx.table_set_columns(&[0, COORD_TYPE_SAFE_MAX]);
        ctx.table_set_cell_gap(Size { width: 1, height: 0 });
        ctx.attr_padding(Rect::two(1, 1));
        ctx.inherit_focus();
        {
            ctx.table_next_row();

            ctx.label("dir-label", loc(LocId::SaveAsDialogPathLabel));
            ctx.label("dir", state.file_picker_pending_dir.as_str());
            ctx.attr_overflow(Overflow::TruncateMiddle);

            ctx.table_next_row();
            ctx.inherit_focus();

            ctx.label("name-label", loc(LocId::SaveAsDialogNameLabel));

            let name_changed = if modal_active {
                false
            } else {
                ctx.editline("name", &mut state.file_picker_pending_name)
            };
            ctx.inherit_focus();

            if !modal_active && ctx.contains_focus() {
                if name_changed && ctx.is_focused() {
                    state.file_picker_pending_name_is_typed = true;
                    update_autocomplete_suggestions(state);
                }
            } else if !state.file_picker_autocomplete.is_empty() {
                state.file_picker_autocomplete.clear();
            }

            if !state.file_picker_autocomplete.is_empty() {
                let bg = ctx.indexed_alpha(IndexedColor::Background, 3, 4);
                let fg = ctx.contrasted(bg);
                let focus_list_beg = ctx.is_focused() && ctx.consume_shortcut(vk::DOWN);
                let focus_list_end = ctx.is_focused() && ctx.consume_shortcut(vk::UP);
                let mut autocomplete_done = ctx.consume_shortcut(vk::ESCAPE);

                ctx.list_begin("suggestions");
                ctx.attr_float(FloatSpec {
                    anchor: Anchor::Last,
                    gravity_x: 0.0,
                    gravity_y: 0.0,
                    offset_x: 0.0,
                    offset_y: 1.0,
                });
                ctx.attr_border();
                ctx.attr_background_rgba(bg);
                ctx.attr_foreground_rgba(fg);
                {
                    for (idx, suggestion) in state.file_picker_autocomplete.iter().enumerate() {
                        let sel = ctx.list_item(false, suggestion.as_str());
                        if sel != ListSelection::Unchanged {
                            state.file_picker_pending_name = suggestion.as_path().into();
                            state.file_picker_pending_name_is_typed = false;
                        }
                        if sel == ListSelection::Activated {
                            autocomplete_done = true;
                        }

                        let is_first = idx == 0;
                        let is_last = idx == state.file_picker_autocomplete.len() - 1;
                        if (is_first && focus_list_beg) || (is_last && focus_list_end) {
                            ctx.list_item_steal_focus();
                        } else if ctx.is_focused()
                            && ((is_first && ctx.consume_shortcut(vk::UP))
                                || (is_last && ctx.consume_shortcut(vk::DOWN)))
                        {
                            ctx.toss_focus_up();
                        }
                    }
                }
                ctx.list_end();

                // If the user typed something, we want to put focus back into the editline.
                // TODO: The input should be processed by the editline and not simply get swallowed.
                if ctx.keyboard_input().is_some() {
                    ctx.set_input_consumed();
                    autocomplete_done = true;
                }

                if autocomplete_done {
                    state.file_picker_autocomplete.clear();
                }
            }

            if !modal_active && ctx.is_focused() && ctx.consume_shortcut(vk::RETURN) {
                activated = true;
            }
        }
        ctx.table_end();

        if state.file_picker_entries.is_none() {
            draw_dialog_saveas_refresh_files(state);
        }

        ctx.scrollarea_begin(
            "directory",
            Size {
                width: 0,
                // -1 for the label (top)
                // -1 for the label (bottom)
                // -1 for the editline (bottom)
                // -1 for the file picker action buttons
                height: height - 5,
            },
        );
        ctx.attr_background_rgba(ctx.indexed_alpha(IndexedColor::Black, 1, 4));
        {
            ctx.next_block_id_mixin(state.file_picker_pending_dir_revision);
            ctx.list_begin("files");
            ctx.inherit_focus();

            for entries in state.file_picker_entries.as_ref().unwrap() {
                for entry in entries {
                    let selected = entry.as_path() == state.file_picker_pending_name;
                    let selection = if modal_active {
                        ctx.list_item(selected, entry.as_str());
                        ListSelection::Unchanged
                    } else {
                        ctx.list_item(selected, entry.as_str())
                    };
                    if selected && state.file_picker_focus_pending_name {
                        ctx.list_item_steal_focus();
                        state.file_picker_focus_pending_name = false;
                    }
                    match selection {
                        ListSelection::Unchanged => {}
                        ListSelection::Selected => {
                            state.file_picker_pending_name = entry.as_path().into();
                            state.file_picker_pending_name_is_typed = false;
                        }
                        ListSelection::Activated => {
                            state.file_picker_pending_name = entry.as_path().into();
                            state.file_picker_pending_name_is_typed = false;
                            activated = true;
                        }
                    }
                    ctx.attr_overflow(Overflow::TruncateMiddle);
                }
            }

            ctx.list_end();
        }
        ctx.scrollarea_end();

        if !modal_active {
            ctx.table_begin("new-folder-action");
            ctx.inherit_focus();
            ctx.attr_intrinsic_size(Size { width: COORD_TYPE_SAFE_MAX, height: 1 });
            ctx.attr_padding(Rect::two(0, 1));
            {
                ctx.table_next_row();
                ctx.inherit_focus();

                if ctx.button("new-folder", loc(LocId::NewFolder), ButtonStyle::default()) {
                    state.file_picker_new_folder = true;
                    state.file_picker_new_folder_name = Default::default();
                }
                ctx.inherit_focus();

                let hidden_label = if state.file_picker_show_hidden {
                    loc(LocId::HideHidden)
                } else {
                    loc(LocId::ShowHidden)
                };
                if ctx.button("hidden", hidden_label, ButtonStyle::default()) {
                    state.file_picker_show_hidden = !state.file_picker_show_hidden;
                    state.file_picker_entries = None;
                    state.file_picker_autocomplete.clear();
                }
                ctx.inherit_focus();

                if ctx.button("close", loc(LocId::Cancel), ButtonStyle::default()) {
                    done = true;
                }
            }
            ctx.table_end();
        }

        if contains_focus
            && (ctx.consume_shortcut(vk::BACK) || ctx.consume_shortcut(kbmod::ALT | vk::UP))
        {
            state.file_picker_pending_name = "..".into();
            activated = true;
        }

        if activated {
            doit = draw_file_picker_update_path(state);

            // Check if the file already exists and show an overwrite warning in that case.
            if state.wants_file_picker != StateFilePicker::Open
                && let Some(path) = doit.as_deref()
                && path.exists()
            {
                state.file_picker_overwrite_warning = doit.take();
            }
        }

        if state.file_picker_new_folder {
            let mut create = false;

            ctx.modal_begin("new-folder", loc(LocId::NewFolder));
            ctx.attr_intrinsic_size(Size { width: 48, height: 5 });
            {
                ctx.table_begin("new-folder");
                ctx.table_set_columns(&[0, COORD_TYPE_SAFE_MAX]);
                ctx.table_set_cell_gap(Size { width: 1, height: 0 });
                ctx.attr_padding(Rect::three(1, 2, 1));
                ctx.inherit_focus();
                {
                    ctx.table_next_row();
                    ctx.inherit_focus();

                    ctx.label("folder-label", loc(LocId::NewFolderDialogNameLabel));
                    ctx.editline("folder-name", &mut state.file_picker_new_folder_name);
                    ctx.attr_intrinsic_size(Size { width: COORD_TYPE_SAFE_MAX, height: 1 });
                    ctx.focus_on_first_present();

                    if ctx.is_focused() && ctx.consume_shortcut(vk::RETURN) {
                        create = true;
                    }

                    ctx.table_next_row();
                    ctx.label("spacer-label", "");
                    ctx.label("spacer", "");

                    ctx.table_next_row();
                    ctx.label("spacer", "");

                    ctx.table_begin("new-folder-actions");
                    ctx.inherit_focus();
                    ctx.table_set_cell_gap(Size { width: 2, height: 0 });
                    {
                        ctx.table_next_row();
                        ctx.inherit_focus();

                        create |= ctx.button(
                            "create",
                            loc(LocId::NewFolderCreate),
                            ButtonStyle::default(),
                        );
                        ctx.inherit_focus();

                        if ctx.button("cancel", loc(LocId::Cancel), ButtonStyle::default()) {
                            state.file_picker_new_folder = false;
                            state.file_picker_new_folder_name = Default::default();
                        }
                    }
                    ctx.table_end();
                }
                ctx.table_end();
            }
            if ctx.modal_end() {
                state.file_picker_new_folder = false;
                state.file_picker_new_folder_name = Default::default();
            }

            if create {
                match create_new_folder(state) {
                    Ok(()) => {
                        state.file_picker_new_folder = false;
                        state.file_picker_new_folder_name = Default::default();
                        ctx.needs_rerender();
                    }
                    Err(err) => error_log_add(ctx, state, err),
                }
            }
        }
    }
    if ctx.modal_end() {
        // Cancelling the picker also cancels closing the document (or exiting) if we're
        // here because the unsaved changes dialog asked to save it first.
        state.wants_exit = false;
        state.wants_close = false;
        done = true;
    }

    if state.file_picker_overwrite_warning.is_some() {
        let mut save;

        ctx.modal_begin("overwrite", loc(LocId::FileOverwriteWarning));
        ctx.attr_background_rgba(ctx.indexed(IndexedColor::Red));
        ctx.attr_foreground_rgba(ctx.indexed(IndexedColor::BrightWhite));
        {
            let contains_focus = ctx.contains_focus();

            ctx.label("description", loc(LocId::FileOverwriteWarningDescription));
            ctx.attr_overflow(Overflow::TruncateTail);
            ctx.attr_padding(Rect::three(1, 2, 1));

            ctx.table_begin("choices");
            ctx.inherit_focus();
            ctx.attr_padding(Rect::three(0, 2, 1));
            ctx.attr_position(Position::Center);
            ctx.table_set_cell_gap(Size { width: 2, height: 0 });
            {
                ctx.table_next_row();
                ctx.inherit_focus();

                save = ctx.button("yes", loc(LocId::Yes), ButtonStyle::default());
                ctx.inherit_focus();

                if ctx.button("no", loc(LocId::No), ButtonStyle::default()) {
                    state.file_picker_overwrite_warning = None;
                }
            }
            ctx.table_end();

            if contains_focus {
                save |= ctx.consume_shortcut(vk::Y);
                if ctx.consume_shortcut(vk::N) {
                    state.file_picker_overwrite_warning = None;
                }
            }
        }
        if ctx.modal_end() {
            state.file_picker_overwrite_warning = None;
        }

        if save {
            doit = state.file_picker_overwrite_warning.take();
        }
    }

    if let Some(path) = doit {
        let res = if state.wants_file_picker == StateFilePicker::Open {
            state.documents.add_file_path(&path).map(|_| ())
        } else if let Some(doc) = state.documents.active_mut() {
            doc.save(Some(path))
        } else {
            Ok(())
        };
        match res {
            Ok(..) => {
                ctx.needs_rerender();
                done = true;
            }
            Err(err) => error_log_add(ctx, state, err),
        }
    }

    if done {
        state.wants_file_picker = StateFilePicker::None;
        state.file_picker_pending_name = Default::default();
        state.file_picker_pending_name_is_typed = false;
        state.file_picker_entries = Default::default();
        state.file_picker_overwrite_warning = Default::default();
        state.file_picker_autocomplete = Default::default();
        state.file_picker_new_folder = Default::default();
        state.file_picker_new_folder_name = Default::default();
        state.file_picker_focus_pending_name = Default::default();
    }
}

fn create_new_folder(state: &mut State) -> apperr::Result<()> {
    let dir = state.file_picker_pending_dir.as_path();
    let path = new_folder_path(state);
    fs::create_dir_all(&path)?;

    state.file_picker_pending_name = path
        .strip_prefix(dir)
        .ok()
        .and_then(|path| path.components().next())
        .map_or(Default::default(), |component| component.as_os_str().into());
    state.file_picker_entries = None;
    state.file_picker_pending_dir_revision = state.file_picker_pending_dir_revision.wrapping_add(1);
    state.file_picker_focus_pending_name = true;
    state.file_picker_autocomplete.clear();
    Ok(())
}

fn new_folder_path(state: &State) -> PathBuf {
    let dir = state.file_picker_pending_dir.as_path();
    path::normalize(&dir.join(&state.file_picker_new_folder_name))
}

// Returns Some(path) if the path refers to a file.
fn draw_file_picker_update_path(state: &mut State) -> Option<PathBuf> {
    let old_path = state.file_picker_pending_dir.as_path();
    // Only typed paths get expanded. This ensures that explicitly picking a file
    // named "$HOME.txt", doesn't expand `$HOME`, making opening it impossible.
    let path = old_path.join(if state.file_picker_pending_name_is_typed {
        path::expand(&state.file_picker_pending_name)
    } else {
        Cow::Borrowed(state.file_picker_pending_name.as_path())
    });
    let path = path::normalize(&path);

    let (dir, name) = if path.is_dir() {
        // If the current path is C:\ and the user selects "..", we want to
        // navigate to the drive picker. Since `path::normalize` will turn C:\.. into C:\,
        // we can detect this by checking if the length of the path didn't change.
        let dir = if cfg!(windows)
            && state.file_picker_pending_name == Path::new("..")
            // It's unnecessary to check the contents of the paths.
            && old_path.as_os_str().len() == path.as_os_str().len()
        {
            Path::new("")
        } else {
            path.as_path()
        };
        (dir, PathBuf::new())
    } else {
        let dir = path.parent().unwrap_or(&path);
        let name = path.file_name().map_or(Default::default(), |s| s.into());
        (dir, name)
    };
    if dir != state.file_picker_pending_dir.as_path() {
        state.file_picker_pending_dir = DisplayablePathBuf::from_path(dir.to_path_buf());
        state.file_picker_pending_dir_revision =
            state.file_picker_pending_dir_revision.wrapping_add(1);
        state.file_picker_entries = None;
    }

    state.file_picker_pending_name = name;
    state.file_picker_pending_name_is_typed = false;
    if state.file_picker_pending_name.as_os_str().is_empty() { None } else { Some(path) }
}

fn draw_dialog_saveas_refresh_files(state: &mut State) {
    let dir = state.file_picker_pending_dir.as_path();
    // ["..", directories, files]
    let mut dirs_files = [Vec::new(), Vec::new(), Vec::new()];

    #[cfg(windows)]
    if dir.as_os_str().is_empty() {
        // If the path is empty, we are at the drive picker.
        // Add all drives as entries.
        for drive in edit::sys::drives() {
            dirs_files[1].push(DisplayablePathBuf::from_string(format!("{drive}:\\")));
        }

        state.file_picker_entries = Some(dirs_files);
        return;
    }

    if cfg!(windows) || dir.parent().is_some() {
        dirs_files[0].push(DisplayablePathBuf::from(".."));
    }

    if let Ok(iter) = fs::read_dir(dir) {
        for entry in iter.flatten() {
            if let Ok(metadata) = entry.metadata() {
                let mut name = entry.file_name();
                if !state.file_picker_show_hidden && name.as_encoded_bytes().starts_with(b".") {
                    continue;
                }

                let dir = metadata.is_dir()
                    || (metadata.is_symlink()
                        && fs::metadata(entry.path()).is_ok_and(|m| m.is_dir()));
                let idx = if dir { 1 } else { 2 };

                if dir {
                    name.push("/");
                }

                dirs_files[idx].push(DisplayablePathBuf::from(name));
            }
        }
    }

    for entries in &mut dirs_files[1..] {
        entries.sort_unstable_by(|a, b| {
            let a = a.as_bytes();
            let b = b.as_bytes();
            icu::compare_strings(a, b)
        });
    }

    state.file_picker_entries = Some(dirs_files);
}

#[inline(never)]
fn update_autocomplete_suggestions(state: &mut State) {
    state.file_picker_autocomplete.clear();

    if state.file_picker_pending_name.as_os_str().is_empty() {
        return;
    }

    let scratch = scratch_arena(None);
    let needle = state.file_picker_pending_name.as_os_str().as_encoded_bytes();
    let mut matches = Vec::new();

    // Using binary search below we'll quickly find the lower bound
    // of items that match the needle (= share a common prefix).
    //
    // The problem is finding the upper bound. Here I'm using a trick:
    // By appending U+10FFFF (the highest possible Unicode code point)
    // we create a needle that naturally yields an upper bound.
    let mut needle_upper_bound = BVec::empty();
    needle_upper_bound.reserve(&*scratch, needle.len() + 4);
    needle_upper_bound.extend_from_slice(&*scratch, needle);
    needle_upper_bound.extend_from_slice(&*scratch, b"\xf4\x8f\xbf\xbf");

    if let Some(dirs_files) = &state.file_picker_entries {
        'outer: for entries in &dirs_files[1..] {
            let lower = entries
                .binary_search_by(|entry| icu::compare_strings(entry.as_bytes(), needle))
                .unwrap_or_else(|i| i);

            for entry in &entries[lower..] {
                let haystack = entry.as_bytes();
                match icu::compare_strings(haystack, &needle_upper_bound) {
                    Ordering::Less => {
                        matches.push(entry.clone());
                        if matches.len() >= 5 {
                            break 'outer; // Limit to 5 suggestions
                        }
                    }
                    // We're looking for suggestions, not for matches.
                    Ordering::Equal => {}
                    // No more matches possible.
                    Ordering::Greater => break,
                }
            }
        }
    }

    state.file_picker_autocomplete = matches;
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_new_folder_path() {
        let mut state = State::new().unwrap();
        state.file_picker_pending_dir = DisplayablePathBuf::from_path(PathBuf::from("/tmp/edit"));
        state.file_picker_new_folder_name = "foo/../bar/baz".into();

        assert_eq!(new_folder_path(&state), Path::new("/tmp/edit/bar/baz"));
    }
}
