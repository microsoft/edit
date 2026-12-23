// Copyright (c) Microsoft Corporation.
// Licensed under the MIT License.

//! A text buffer for a text editor.
//!
//! Implements a Unicode-aware, layout-aware text buffer for terminals.
//! It's based on a gap buffer. It has no line cache and instead relies
//! on the performance of the ucd module for fast text navigation.
//!
//! ---
//!
//! If the project ever outgrows a basic gap buffer (e.g. to add time travel)
//! an ideal, alternative architecture would be a piece table with immutable trees.
//! The tree nodes can be allocated on the same arena allocator as the added chunks,
//! making lifetime management fairly easy. The algorithm is described here:
//! * <https://cdacamar.github.io/data%20structures/algorithms/benchmarking/text%20editors/c++/editor-data-structures/>
//! * <https://github.com/cdacamar/fredbuf>
//!
//! The downside is that text navigation & search takes a performance hit due to small chunks.
//! The solution to the former is to keep line caches, which further complicates the architecture.
//! There's no solution for the latter. However, there's a chance that the performance will still be sufficient.

mod gap_buffer;
mod navigation;

use std::borrow::Cow;
use std::cell::UnsafeCell;
use std::fs::File;
use std::io::{self, Read as _, Write as _};
use std::mem::{self, MaybeUninit};
use std::ops::Range;
use std::rc::Rc;
use std::str;

pub use gap_buffer::GapBuffer;

use crate::arena::{Arena, arena_write_fmt, scratch_arena};
use crate::cell::SemiRefCell;
use crate::clipboard::Clipboard;
use crate::collections::{BString, BVec};
use crate::document::{ReadableDocument, WriteableDocument};
use crate::framebuffer::{Attributes, Framebuffer, IndexedColor};
use crate::helpers::*;
use crate::lsh::cache::HighlighterCache;
use crate::lsh::{HighlightKind, Highlighter, Language};
use crate::oklab::StraightRgba;
use crate::simd::memchr2;
use crate::unicode::{self, Cursor, MeasurementConfig};
use crate::{icu, simd};

/// The margin template is used for line numbers.
/// The max. line number we should ever expect is probably 64-bit,
/// and so this template fits 19 digits, followed by " │ ".
const MARGIN_TEMPLATE: &[u8] = "                    │ ".as_bytes();
/// Just a bunch of whitespace you can use for turning tabs into spaces.
/// Happens to reuse MARGIN_TEMPLATE, because it has sufficient whitespace.
const TAB_WHITESPACE: &[u8] = MARGIN_TEMPLATE;
const VISUAL_SPACE: &[u8] = "･".as_bytes();
const VISUAL_SPACE_PREFIX_ADD: usize = '･'.len_utf8() - 1;
const VISUAL_TAB: &[u8] = "￫       ".as_bytes();
const VISUAL_TAB_PREFIX_ADD: usize = '￫'.len_utf8() - 1;

#[derive(Debug)]
pub enum IoError {
    Io(io::Error),
    Icu(icu::Error),
}

pub type IoResult<T> = std::result::Result<T, IoError>;

impl From<io::Error> for IoError {
    fn from(err: io::Error) -> Self {
        Self::Io(err)
    }
}

impl From<icu::Error> for IoError {
    fn from(err: icu::Error) -> Self {
        Self::Icu(err)
    }
}

/// Stores statistics about the whole document.
#[derive(Copy, Clone)]
pub struct TextBufferStatistics {
    logical_lines: CoordType,
    visual_lines: CoordType,
}

/// Stores the active text selection anchors.
///
/// The two points are not sorted. Instead, `beg` refers to where the selection
/// started being made and `end` refers to the currently being updated position.
#[derive(Debug, Copy, Clone, Eq, PartialEq)]
struct TextBufferSelection {
    beg: Point,
    end: Point,
}

/// Self-explanatory.
#[derive(Debug, Copy, Clone, Eq, PartialEq)]
enum NewlineFormat {
    Lf,
    CrLf,
}

impl NewlineFormat {
    fn as_str(&self) -> &'static str {
        match self {
            Self::Lf => "\n",
            Self::CrLf => "\r\n",
        }
    }
}

/// In order to group actions into a single undo step,
/// we need to know the type of action that was performed.
/// This stores the action type.
#[derive(Copy, Clone, Eq, PartialEq)]
enum HistoryType {
    Other,
    Write,
    Delete,
}

/// An undo/redo entry.
enum HistoryEntry {
    Text(TextHistoryEntry),
    NewlineFormat(NewlineFormatHistoryEntry),
}

impl HistoryEntry {
    fn generation_before(&self) -> u32 {
        match self {
            Self::Text(entry) => entry.generation_before,
            Self::NewlineFormat(entry) => entry.generation_before,
        }
    }
}

struct TextHistoryEntry {
    /// [`GapBuffer::generation`] before the change was made.
    ///
    /// **NOTE:** Entries with the same generation are grouped together.
    generation_before: u32,
    /// Exact replacement position, which may be inside a grapheme.
    offset: usize,
    /// Logical line number where the change took place.
    logical_y: CoordType,
    /// Text that was deleted from the buffer.
    deleted: Vec<u8>,
    /// Text that was added to the buffer.
    added: Vec<u8>,
    /// [`TextBuffer::cursor`] position before the change was made.
    cursor_before: Point,
    /// [`TextBuffer::selection`] before the change was made.
    selection_before: Option<TextBufferSelection>,
    /// Logical line count before the change was made.
    logical_lines_before: CoordType,
}

struct NewlineFormatHistoryEntry {
    /// [`GapBuffer::generation`] before the change was made.
    ///
    /// **NOTE:** Entries with the same generation are grouped together.
    generation_before: u32,
    /// Newline format before the change was made.
    newline_format_before: NewlineFormat,
    /// Newline normalization before the change was made.
    newline_normalization_before: Option<NewlineFormat>,
}

/// Caches an ICU search operation.
struct ActiveSearch {
    /// The search pattern.
    pattern: String,
    /// The search options.
    options: SearchOptions,
    /// The ICU `UText` object.
    text: icu::Text,
    /// The ICU `URegularExpression` object.
    regex: icu::Regex,
    /// [`GapBuffer::generation`] when the search was created.
    /// This is used to detect if we need to refresh the
    /// [`ActiveSearch::regex`] object.
    buffer_generation: u32,
    /// [`TextBuffer::selection_generation`] when the search was
    /// created. When the user manually selects text, we need to
    /// refresh the [`ActiveSearch::pattern`] with it.
    selection_generation: u32,
    /// Number of capture groups (excluding group 0) of the pattern.
    group_count: usize,
    /// Consecutive hits of a single uninterrupted [`ActiveSearch::regex`] scan.
    /// The regex is positioned right after the last one, so the scan can be continued with `next()`.
    /// Resetting a regex to the start of an earlier hit doesn't necessarily reproduce it (e.g. `\G`),
    /// which is why the hits are cached instead. Valid as long as `buffer_generation` is current.
    hits: Vec<Range<usize>>,
    /// The capture groups of each hit in `hits`, `group_count` per hit.
    hit_groups: Vec<Range<usize>>,
    /// The offset the scan started at, or `None` if there's no scan.
    scan_origin: Option<usize>,
    /// True if hits were dropped from the front of `hits` to limit its size.
    scan_truncated: bool,
    /// True if the scan reached the end of the buffer.
    scan_done: bool,
    /// The hit that's currently selected, or `None` if there's none.
    current: Option<Range<usize>>,
    /// The capture groups of `current`.
    current_groups: Vec<Range<usize>>,
    /// Where to continue searching after replacing a zero-width hit.
    resume_offset: Option<usize>,
}

impl ActiveSearch {
    /// Limits the number of cached hits to bound memory usage.
    const MAX_HITS: usize = 64 * 1024;

    fn invalidate(&mut self) {
        self.hits.clear();
        self.hit_groups.clear();
        self.scan_origin = None;
        self.scan_truncated = false;
        self.scan_done = false;
        self.current = None;
        self.current_groups.clear();
    }

    /// True if a scan over the entire buffer found nothing.
    fn has_no_hits(&self) -> bool {
        self.scan_origin == Some(0)
            && !self.scan_truncated
            && self.scan_done
            && self.hits.is_empty()
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum SearchDirection {
    Forward,
    Backward,
}

/// Options for a search operation.
#[derive(Default, Clone, Copy, Eq, PartialEq)]
pub struct SearchOptions {
    /// If true, the search is case-sensitive.
    pub match_case: bool,
    /// If true, the search matches whole words.
    pub whole_word: bool,
    /// If true, the search uses regex.
    pub use_regex: bool,
}

enum RegexReplacement<'a> {
    Group(i32),
    Text(BVec<'a, u8>),
}

/// Tracks the affected logical lines, ending at an unaffected line start or EOF.
struct ActiveEditLineInfo {
    /// Points to the start of the currently being edited line.
    safe_start: Cursor,
    /// Height before editing, extended as deletions reach previously unaffected lines.
    height_before: CoordType,
    /// Follows byte shifts during editing; unlike a Cursor, it needs no coordinate updates.
    end_offset: usize,
}

/// Undo/redo grouping works by recording a set of "overrides",
/// which are then applied in [`TextBuffer::edit_begin()`].
/// This allows us to create a group of edits that all share a
/// common `generation_before` and can be undone/redone together.
/// This struct stores those overrides.
struct ActiveEditGroupInfo {
    /// [`TextBuffer::cursor`] position before the change was made.
    cursor_before: Point,
    /// [`TextBuffer::selection`] before the change was made.
    selection_before: Option<TextBufferSelection>,
    /// Logical line count before the group began.
    logical_lines_before: CoordType,
    /// [`GapBuffer::generation`] before the change was made.
    ///
    /// **NOTE:** Entries with the same generation are grouped together.
    generation_before: u32,
}

/// Char- or word-wise navigation? Your choice.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum CursorMovement {
    Grapheme,
    Word,
}

/// See [`TextBuffer::move_selected_lines`].
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum MoveLineDirection {
    Up,
    Down,
}

/// The result of a call to [`TextBuffer::render()`].
pub struct RenderResult {
    /// The maximum visual X position we encountered during rendering.
    pub visual_pos_x_max: CoordType,
}

/// A [`TextBuffer`] with inner mutability.
pub type TextBufferCell = SemiRefCell<TextBuffer>;

/// A [`TextBuffer`] inside an [`Rc`].
///
/// We need this because the TUI system needs to borrow
/// the given text buffer(s) until after the layout process.
pub type RcTextBuffer = Rc<TextBufferCell>;

/// A text buffer for a text editor.
pub struct TextBuffer {
    buffer: GapBuffer,

    undo_stack: Vec<SemiRefCell<HistoryEntry>>,
    redo_stack: Vec<SemiRefCell<HistoryEntry>>,
    last_history_type: HistoryType,
    last_save_generation: u32,

    active_edit_group: Option<ActiveEditGroupInfo>,
    active_edit_line_info: SemiRefCell<Option<ActiveEditLineInfo>>,
    active_edit_depth: i32,
    active_edit_off: usize,

    stats: TextBufferStatistics,
    cursor: Cursor,
    // When scrolling significant amounts of text away from the cursor,
    // rendering will naturally slow down proportionally to the distance.
    // To avoid this, we cache the cursor position for rendering.
    // Must be cleared on every edit or reflow.
    cursor_for_rendering: Option<Cursor>,
    selection: Option<TextBufferSelection>,
    selection_generation: u32,
    search: Option<UnsafeCell<ActiveSearch>>,
    highlighter_cache: HighlighterCache,

    width: CoordType,
    margin_width: CoordType,
    margin_enabled: bool,
    word_wrap_column: CoordType,
    word_wrap_enabled: bool,
    tab_size: CoordType,
    indent_with_tabs: bool,
    line_highlight_enabled: bool,
    language: Option<&'static Language>,
    ruler: CoordType,
    encoding: &'static str,
    newline_format: NewlineFormat,
    newline_normalization: Option<NewlineFormat>,
    insert_final_newline: bool,
    overtype: bool,

    wants_cursor_visibility: bool,
}

impl TextBuffer {
    /// Creates a new text buffer inside an [`Rc`].
    /// See [`TextBuffer::new()`].
    pub fn new_rc(small: bool) -> io::Result<RcTextBuffer> {
        let buffer = Self::new(small)?;
        Ok(Rc::new(SemiRefCell::new(buffer)))
    }

    /// Creates a new text buffer. With `small` you can control
    /// if the buffer is optimized for <1MiB contents.
    pub fn new(small: bool) -> io::Result<Self> {
        Ok(Self {
            buffer: GapBuffer::new(small)?,

            undo_stack: Default::default(),
            redo_stack: Default::default(),
            last_history_type: HistoryType::Other,
            last_save_generation: 0,

            active_edit_group: None,
            active_edit_line_info: SemiRefCell::new(None),
            active_edit_depth: 0,
            active_edit_off: 0,

            stats: TextBufferStatistics { logical_lines: 1, visual_lines: 1 },
            cursor: Default::default(),
            cursor_for_rendering: None,
            selection: None,
            selection_generation: 0,
            search: None,
            highlighter_cache: HighlighterCache::new(),

            width: 0,
            margin_width: 0,
            margin_enabled: false,
            word_wrap_column: 0,
            word_wrap_enabled: false,
            tab_size: 4,
            indent_with_tabs: false,
            line_highlight_enabled: false,
            language: None,
            ruler: 0,
            encoding: "UTF-8",
            newline_format: if cfg!(windows) { NewlineFormat::CrLf } else { NewlineFormat::Lf },
            newline_normalization: None,
            insert_final_newline: false, // NOTE: Even with POSIX, single-line buffers need this to be false
            overtype: false,

            wants_cursor_visibility: false,
        })
    }

    /// Length of the document in bytes.
    pub fn text_length(&self) -> usize {
        self.buffer.len()
    }

    /// Number of logical lines in the document,
    /// that is, lines separated by newlines.
    pub fn logical_line_count(&self) -> CoordType {
        self.stats.logical_lines
    }

    /// Number of visual lines in the document,
    /// that is, the number of lines after layout.
    pub fn visual_line_count(&self) -> CoordType {
        self.stats.visual_lines
    }

    /// Does the buffer need to be saved?
    pub fn is_dirty(&self) -> bool {
        self.last_save_generation != self.buffer.generation()
    }

    /// The current document revision.
    ///
    /// Undo/redo restores historical generations.
    pub fn generation(&self) -> u32 {
        self.buffer.generation()
    }

    /// Force the buffer to be dirty (needs to be saved to disk).
    pub fn mark_as_dirty(&mut self) {
        // NOTE: This technically may collide after 2^32 edits. Is that a realistic concern?
        self.last_save_generation = u32::MAX;
    }

    /// Force the buffer to be clean (has been saved to disk).
    /// Use this with caution. It's called automatically on write().
    pub fn mark_as_clean(&mut self) {
        self.undo_barrier();
        self.last_save_generation = self.buffer.generation();
    }

    /// The encoding used during reading/writing. "UTF-8" is the default.
    pub fn encoding(&self) -> &'static str {
        self.encoding
    }

    /// Set the encoding used during reading/writing.
    pub fn set_encoding(&mut self, encoding: &'static str) {
        if self.encoding != encoding {
            self.encoding = encoding;
            self.mark_as_dirty();
        }
    }

    /// The newline type used in the document. LF or CRLF.
    pub fn is_crlf(&self) -> bool {
        self.newline_format == NewlineFormat::CrLf
    }

    /// Changes the newline type without normalizing the document.
    pub fn set_crlf(&mut self, crlf: bool) {
        self.newline_format = if crlf { NewlineFormat::CrLf } else { NewlineFormat::Lf };
    }

    /// Selects the insertion and output newline format without modifying stored text.
    /// Undo restores the previous preference, including preservation of mixed line endings.
    pub fn normalize_newlines(&mut self, crlf: bool) {
        let format = if crlf { NewlineFormat::CrLf } else { NewlineFormat::Lf };
        if self.newline_normalization == Some(format) && self.newline_format == format {
            return;
        }

        self.undo_barrier();

        self.redo_stack.clear();
        self.undo_stack.push(SemiRefCell::new(HistoryEntry::NewlineFormat(
            NewlineFormatHistoryEntry {
                generation_before: self
                    .active_edit_group
                    .as_ref()
                    .map_or(self.buffer.generation(), |group| group.generation_before),
                newline_format_before: self.newline_format,
                newline_normalization_before: self.newline_normalization,
            },
        )));

        self.newline_format = format;
        self.newline_normalization = Some(format);
        self.buffer.bump_generation();
    }

    /// If enabled, automatically insert a final newline
    /// when typing at the end of the file.
    pub fn set_insert_final_newline(&mut self, enabled: bool) {
        self.insert_final_newline = enabled;
    }

    /// Whether to insert or overtype text when writing.
    pub fn is_overtype(&self) -> bool {
        self.overtype
    }

    /// Set the overtype mode.
    pub fn set_overtype(&mut self, overtype: bool) {
        self.overtype = overtype;
    }

    /// Gets the byte offset of the cursor.
    pub fn cursor_offset(&self) -> usize {
        self.cursor.offset
    }

    /// Gets the logical cursor position, that is,
    /// the position in lines and graphemes per line.
    pub fn cursor_logical_pos(&self) -> Point {
        self.cursor.logical_pos
    }

    /// Gets the visual cursor position, that is,
    /// the position in laid out rows and columns.
    pub fn cursor_visual_pos(&self) -> Point {
        self.cursor.visual_pos
    }

    /// Gets the width of the left margin.
    pub fn margin_width(&self) -> CoordType {
        self.margin_width
    }

    /// Is the left margin enabled?
    pub fn set_margin_enabled(&mut self, enabled: bool) -> bool {
        if self.margin_enabled == enabled {
            false
        } else {
            self.margin_enabled = enabled;
            self.reflow();
            true
        }
    }

    /// Gets the width of the text contents for layout.
    pub fn text_width(&self) -> CoordType {
        self.width - self.margin_width
    }

    /// Ask the TUI system to scroll the buffer and make the cursor visible.
    ///
    /// TODO: This function shows that [`TextBuffer`] is poorly abstracted
    /// away from the TUI system. The only reason this exists is so that
    /// if someone outside the TUI code enables word-wrap, the TUI code
    /// recognizes this and scrolls the cursor into view. But outside of this
    /// scrolling, views, etc., are all UI concerns = this should not be here.
    pub fn make_cursor_visible(&mut self) {
        self.wants_cursor_visibility = true;
    }

    /// For the TUI code to retrieve a prior [`TextBuffer::make_cursor_visible()`] request.
    pub fn take_cursor_visibility_request(&mut self) -> bool {
        mem::take(&mut self.wants_cursor_visibility)
    }

    /// Is word-wrap enabled?
    ///
    /// Technically, this is a misnomer, because it's line-wrapping.
    pub fn is_word_wrap_enabled(&self) -> bool {
        self.word_wrap_enabled
    }

    /// Enable or disable word-wrap.
    ///
    /// NOTE: It's expected that the tui code calls `set_width()` sometime after this.
    /// This will then trigger the actual recalculation of the cursor position.
    pub fn set_word_wrap(&mut self, enabled: bool) {
        if self.word_wrap_enabled != enabled {
            self.word_wrap_enabled = enabled;
            self.width = 0; // Force a reflow.
            self.make_cursor_visible();
        }
    }

    /// Set the width available for layout.
    ///
    /// Ideally this would be a pure UI concern, but the text buffer needs this
    /// so that it can abstract away  visual cursor movement such as "go a line up".
    /// What would that even mean if it didn't know how wide a line is?
    pub fn set_width(&mut self, width: CoordType) -> bool {
        if width <= 0 || width == self.width {
            false
        } else {
            self.width = width;
            self.reflow();
            true
        }
    }

    /// Set the tab width. Could be anything, but is expected to be 1-8.
    pub fn tab_size(&self) -> CoordType {
        self.tab_size
    }

    /// Set the tab size. Clamped to 1-8.
    pub fn set_tab_size(&mut self, width: CoordType) -> bool {
        let width = width.clamp(1, 8);
        if width == self.tab_size {
            false
        } else {
            self.tab_size = width;
            self.reflow();
            true
        }
    }

    /// Calculates the amount of spaces a tab key press would insert at the given column.
    /// This also equals the visual width of an actual tab character.
    ///
    /// This exists because Rust doesn't have range constraints yet, and without
    /// them assembly blows up in size by 7x. It's a recurring issue with Rust.
    #[inline]
    fn tab_size_eval(&self, column: CoordType) -> CoordType {
        // SAFETY: `set_tab_size` clamps `self.tab_size` to 1-8.
        unsafe { std::hint::assert_unchecked(self.tab_size >= 1 && self.tab_size <= 8) };
        self.tab_size - (column % self.tab_size)
    }

    /// If the cursor is at an indentation of `column`, this returns
    /// the column to which a backspace key press would delete to.
    #[inline]
    fn tab_size_prev_column(&self, column: CoordType) -> CoordType {
        // SAFETY: `set_tab_size` clamps `self.tab_size` to 1-8.
        unsafe { std::hint::assert_unchecked(self.tab_size >= 1 && self.tab_size <= 8) };
        (column - 1).max(0) / self.tab_size * self.tab_size
    }

    /// Returns whether tabs are used for indentation.
    pub fn indent_with_tabs(&self) -> bool {
        self.indent_with_tabs
    }

    /// Sets whether tabs or spaces are used for indentation.
    pub fn set_indent_with_tabs(&mut self, indent_with_tabs: bool) {
        self.indent_with_tabs = indent_with_tabs;
    }

    /// Sets whether the line the cursor is on should be highlighted.
    pub fn set_line_highlight_enabled(&mut self, enabled: bool) {
        self.line_highlight_enabled = enabled;
    }

    pub fn language(&self) -> Option<&'static Language> {
        self.language
    }

    pub fn set_language(&mut self, language: Option<&'static Language>) {
        self.language = language;
        self.highlighter_cache.invalidate_from(0);
    }

    /// Sets a ruler column, e.g. 80.
    pub fn set_ruler(&mut self, column: CoordType) {
        self.ruler = column;
    }

    pub fn reflow(&mut self) {
        self.reflow_internal(true);
    }

    fn recalc_after_content_changed(&mut self) {
        self.reflow_internal(false);
    }

    fn reflow_internal(&mut self, force: bool) {
        let word_wrap_column_before = self.word_wrap_column;

        {
            // +1 onto logical_lines, because line numbers are 1-based.
            // +1 onto log10, because we want the digit width and not the actual log10.
            // +3 onto log10, because we append " | " to the line numbers to form the margin.
            self.margin_width = if self.margin_enabled {
                self.stats.logical_lines.ilog10() as CoordType + 4
            } else {
                0
            };

            let text_width = self.text_width();
            // 2 columns are required, because otherwise wide glyphs wouldn't ever fit.
            self.word_wrap_column =
                if self.word_wrap_enabled && text_width >= 2 { text_width } else { 0 };
        }

        self.cursor_for_rendering = None;

        if force || self.word_wrap_column != word_wrap_column_before {
            // Recalculate the cursor position.
            self.cursor = self.cursor_move_to_logical_internal(
                if self.word_wrap_column > 0 {
                    Default::default()
                } else {
                    self.goto_line_start(self.cursor, self.cursor.logical_pos.y)
                },
                self.cursor.logical_pos,
            );

            // Recalculate the line statistics.
            if self.word_wrap_column > 0 {
                let end = self.cursor_move_to_logical_internal(self.cursor, Point::MAX);
                self.stats.visual_lines = end.visual_pos.y + 1;
            } else {
                self.stats.visual_lines = self.stats.logical_lines;
            }
        }
    }

    /// Replaces the entire buffer contents with the given `text`.
    /// Assumes that the line count doesn't change.
    pub fn copy_from_str(&mut self, text: &dyn ReadableDocument) {
        if self.buffer.copy_from(text) {
            self.recalc_after_content_swap();
            self.cursor_move_to_logical(Point { x: CoordType::MAX, y: 0 });

            let delete = self.buffer.len() - self.cursor.offset;
            if delete != 0 {
                self.buffer.allocate_gap(self.cursor.offset, 0, delete);
            }
        }
    }

    fn recalc_after_content_swap(&mut self) {
        // If the buffer was changed, nothing we previously saved can be relied upon.
        self.undo_stack.clear();
        self.redo_stack.clear();
        self.undo_barrier();
        self.cursor = Default::default();
        self.newline_normalization = None;
        self.set_selection(None);
        self.mark_as_clean();
        self.reflow();
        self.highlighter_cache.invalidate_from(0);
    }

    /// Copies the contents of the buffer into a string.
    pub fn save_as_string(&mut self, dst: &mut dyn WriteableDocument) {
        self.buffer.copy_into(dst);
        self.mark_as_clean();
    }

    /// Reads a file from disk into the text buffer, detecting encoding and BOM.
    pub fn read_file(&mut self, file: &mut File, encoding: Option<&'static str>) -> IoResult<()> {
        let scratch = scratch_arena(None);
        let buf = scratch.alloc_uninit_array();
        let mut first_chunk_len = 0;
        let mut read = 0;

        // Read enough bytes to detect the BOM.
        while first_chunk_len < BOM_MAX_LEN {
            read = file_read_uninit(file, &mut buf[first_chunk_len..])?;
            if read == 0 {
                break;
            }
            first_chunk_len += read;
        }

        if let Some(encoding) = encoding {
            self.encoding = encoding;
        } else {
            let bom = detect_bom(unsafe { buf[..first_chunk_len].assume_init_ref() });
            self.encoding = bom.unwrap_or("UTF-8");
        }

        // TODO: Since reading the file can fail, we should ensure that we also reset the cursor here.
        // I don't do it, so that `recalc_after_content_swap()` works.
        self.buffer.clear();

        let done = read == 0;
        if self.encoding == "UTF-8" {
            self.read_file_as_utf8(file, buf, first_chunk_len, done)?;
        } else {
            self.read_file_with_icu(file, buf, first_chunk_len, done)?;
        }

        // Figure out
        // * the logical line count
        // * the newline type (LF or CRLF)
        // * the indentation type (tabs or spaces)
        // * whether there's a final newline
        {
            let chunk = self.read_forward(0);
            let mut offset = 0;
            let mut lines = 0;
            // Number of lines ending in CRLF.
            let mut crlf_count = 0;
            // Number of lines starting with a tab.
            let mut tab_indentations = 0;
            // Number of lines starting with a space.
            let mut space_indentations = 0;
            // Histogram of the indentation depth of lines starting with between 2 and 8 spaces.
            // In other words, `space_indentation_sizes[0]` is the number of lines starting with 2 spaces.
            let mut space_indentation_sizes = [0; 7];

            loop {
                // Check if the line starts with a tab.
                if offset < chunk.len() && chunk[offset] == b'\t' {
                    tab_indentations += 1;
                } else {
                    // Otherwise, check how many spaces the line starts with. Searching for >8 spaces
                    // allows us to reject lines that have more than 1 level of indentation.
                    let space_indentation =
                        chunk[offset..].iter().take(9).take_while(|&&c| c == b' ').count();

                    // We'll also reject lines starting with 1 space, because that's too fickle as a heuristic.
                    if (2..=8).contains(&space_indentation) {
                        space_indentations += 1;

                        // If we encounter an indentation depth of 6, it may either be a 6-space indentation,
                        // two 3-space indentation or 3 2-space indentations. To make this work, we increment
                        // all 3 possible histogram slots.
                        //   2 -> 2
                        //   3 -> 3
                        //   4 -> 4 2
                        //   5 -> 5
                        //   6 -> 6 3 2
                        //   7 -> 7
                        //   8 -> 8 4 2
                        space_indentation_sizes[space_indentation - 2] += 1;
                        if space_indentation & 4 != 0 {
                            space_indentation_sizes[0] += 1;
                        }
                        if space_indentation == 6 || space_indentation == 8 {
                            space_indentation_sizes[space_indentation / 2 - 2] += 1;
                        }
                    }
                }

                (offset, lines) = simd::lines_fwd(chunk, offset, lines, lines + 1);

                // Check if the preceding line ended in CRLF.
                if offset >= 2 && &chunk[offset - 2..offset] == b"\r\n" {
                    crlf_count += 1;
                }

                // We'll limit our heuristics to the first 1000 lines.
                // That should hopefully be enough in practice.
                if offset >= chunk.len() || lines >= 1000 {
                    break;
                }
            }

            // We'll assume CRLF if more than half of the lines end in CRLF. If there is only a single line, we'll use the platform default.
            let newlines_are_crlf = if lines == 0 { cfg!(windows) } else { crlf_count > lines / 2 };
            let newline_format =
                if newlines_are_crlf { NewlineFormat::CrLf } else { NewlineFormat::Lf };

            // We'll assume tabs if there are more lines starting with tabs than with spaces.
            let indent_with_tabs = tab_indentations > space_indentations;
            let tab_size = if indent_with_tabs {
                // Tabs will get a visual size of 4 spaces by default.
                4
            } else {
                // Otherwise, we'll assume the most common indentation depth.
                // If there are conflicting indentation depths, we'll prefer the maximum, because in the loop
                // above we incremented the histogram slot for 2-spaces when encountering 4-spaces and so on.
                let mut max = 1;
                let mut tab_size = 4;
                for (i, &count) in space_indentation_sizes.iter().enumerate() {
                    if count >= max {
                        max = count;
                        tab_size = i as CoordType + 2;
                    }
                }
                tab_size
            };

            // If the file has more than 1000 lines, figure out how many are remaining.
            if offset < chunk.len() {
                (_, lines) = simd::lines_fwd(chunk, offset, lines, CoordType::MAX);
            }

            let final_newline = chunk.ends_with(b"\n");

            // Add 1, because the last line doesn't end in a newline (it ends in the literal end).
            self.stats.logical_lines = lines + 1;
            self.stats.visual_lines = self.stats.logical_lines;
            self.newline_format = newline_format;
            self.insert_final_newline = final_newline;
            self.indent_with_tabs = indent_with_tabs;
            self.tab_size = tab_size;
        }

        self.recalc_after_content_swap();
        Ok(())
    }

    fn read_file_as_utf8(
        &mut self,
        file: &mut File,
        buf: &mut [MaybeUninit<u8>; 4 * KIBI],
        first_chunk_len: usize,
        done: bool,
    ) -> io::Result<()> {
        // Get the length of the file. 0 = not a file.
        let file_len = if done {
            // But if the first 4KiB read already contains the entire file, we won't need
            // the file length below (we early return). The value here doesn't matter.
            0
        } else {
            // We can't acquire the length on pipes, for instance.
            file.metadata().ok().and_then(|m| m.len().try_into().ok()).unwrap_or(0)
        };

        // If we have a file length, reserve enough space for it.
        // The call is a no-op for small files (currently <4GiB).
        if file_len > 0 {
            self.buffer.try_reserve(file_len);
        }

        // Handle the first chunk we already read for encoding detection.
        {
            let mut first_chunk = unsafe { buf[..first_chunk_len].assume_init_ref() };
            if first_chunk.starts_with(b"\xEF\xBB\xBF") {
                first_chunk = &first_chunk[3..];
                self.encoding = "UTF-8 BOM";
            }

            self.buffer.replace(0..0, first_chunk);
        }
        if done {
            return Ok(());
        }

        loop {
            let chunk_size = if file_len > 0 {
                // If we know the file length:
                // * Read the file until the end
                // * And if we're still reading at that point, read in 4KiB chunks (e.g. if someone wrote
                //   to the file concurrently; typically this won't happen, so the chunk size is small).
                file_len.checked_sub(self.text_length()).unwrap_or(4 * KIBI)
            } else {
                // For pipes, sockets, etc., read in 128KiB chunks, because anything smaller has poor perf.
                128 * KIBI
            };

            let gap = self.buffer.allocate_gap(self.text_length(), chunk_size, 0);
            if gap.is_empty() {
                break;
            }

            let read = file.read(gap)?;
            if read == 0 {
                break;
            }

            self.buffer.commit_gap(read);
        }

        Ok(())
    }

    fn read_file_with_icu(
        &mut self,
        file: &mut File,
        buf: &mut [MaybeUninit<u8>; 4 * KIBI],
        first_chunk_len: usize,
        mut done: bool,
    ) -> IoResult<()> {
        let scratch = scratch_arena(None);
        let pivot_buffer = scratch.alloc_uninit_slice(4 * KIBI);
        let mut c = icu::Converter::new(pivot_buffer, self.encoding, "UTF-8")?;
        let mut first_chunk = unsafe { buf[..first_chunk_len].assume_init_ref() };

        while !first_chunk.is_empty() {
            let off = self.text_length();
            let gap = self.buffer.allocate_gap(off, 8 * KIBI, 0);
            let (input_advance, mut output_advance) =
                c.convert(first_chunk, slice_as_uninit_mut(gap))?;

            // Remove the BOM from the file, if this is the first chunk.
            // Our caller ensures to only call us once the BOM has been identified,
            // which means that if there's a BOM it must be wholly contained in this chunk.
            if off == 0 {
                let written = &mut gap[..output_advance];
                if written.starts_with(b"\xEF\xBB\xBF") {
                    written.copy_within(3.., 0);
                    output_advance -= 3;
                }
            }

            self.buffer.commit_gap(output_advance);
            first_chunk = &first_chunk[input_advance..];
        }

        let mut buf_len = 0;

        loop {
            if !done {
                let read = file_read_uninit(file, &mut buf[buf_len..])?;
                buf_len += read;
                done = read == 0;
            }

            let gap = self.buffer.allocate_gap(self.text_length(), 8 * KIBI, 0);
            if gap.is_empty() {
                break;
            }

            let read = unsafe { buf[..buf_len].assume_init_ref() };
            let (input_advance, output_advance) = c.convert(read, slice_as_uninit_mut(gap))?;

            self.buffer.commit_gap(output_advance);

            let flush = done && buf_len == 0;
            buf_len -= input_advance;
            buf.copy_within(input_advance.., 0);

            if flush {
                break;
            }
        }

        Ok(())
    }

    /// Writes the text buffer contents to a file, handling BOM and encoding.
    pub fn write_file(&mut self, file: &mut File) -> IoResult<()> {
        let utf8 = self.encoding.starts_with("UTF-8");
        let bom = self.encoding == "UTF-8 BOM"
            || self.encoding.starts_with("UTF-16")
            || self.encoding.starts_with("UTF-32")
            || self.encoding == "GB18030";

        let scratch = scratch_arena(None);
        let converter = if !utf8 {
            let pivot_buffer = scratch.alloc_uninit_slice(BUF_WRITER_CAP);
            let c = icu::Converter::new(pivot_buffer, "UTF-8", self.encoding)?;
            Some(c)
        } else {
            None
        };
        let mut writer = EncodingWriter::new(file, scratch.alloc_uninit_array(), converter);
        let mut offset = 0;
        let mut pending_cr = false;

        if bom {
            writer.write(b"\xEF\xBB\xBF")?;
        }

        loop {
            let chunk = self.read_forward(offset);
            offset += chunk.len();

            // If the last chunk ended on a CR, we need to check if it was a CRLF sequence.
            // If it wasn't, we write the CR we swallowed previously.
            if pending_cr {
                if chunk.first() != Some(&b'\n') {
                    writer.write(b"\r")?;
                }
                pending_cr = false;
            }

            if chunk.is_empty() {
                break;
            }

            if let Some(newline) = self.newline_normalization {
                let newline = newline.as_str().as_bytes();
                let mut off = 0;

                loop {
                    // NOTE: simd::lines_fwd is meant for traversing many lines efficiently. Its constant overhead
                    // is much larger than for memchr2, whose use doubles write perf here (to ~7GB/s for me).
                    let next = simd::memchr2(b'\n', b'\n', chunk, off);
                    let hit = next < chunk.len();
                    let line = &chunk[off..next];

                    // If the line ends on a CR, we defer decision to the next chunk to see if it was a CRLF.
                    pending_cr = !hit && line.ends_with(b"\r");

                    // Strip CR/LF from the line.
                    let line = unicode::strip_newline(line);

                    writer.write(line)?;

                    if hit {
                        writer.write(newline)?;
                        off = next + 1;
                    } else {
                        break;
                    }
                }
            } else {
                writer.write(chunk)?;
            }
        }

        writer.flush()?;
        self.mark_as_clean();
        Ok(())
    }

    /// Returns the current selection.
    pub fn has_selection(&self) -> bool {
        self.selection.is_some()
    }

    fn set_selection(&mut self, selection: Option<TextBufferSelection>) -> u32 {
        self.selection = selection.filter(|s| s.beg != s.end);
        self.selection_generation = self.selection_generation.wrapping_add(1);
        self.selection_generation
    }

    /// Moves the cursor by `offset` and updates the selection to contain it.
    pub fn selection_update_offset(&mut self, offset: usize) {
        self.set_cursor_for_selection(self.cursor_move_to_offset_internal(self.cursor, offset));
    }

    /// Moves the cursor to `visual_pos` and updates the selection to contain it.
    pub fn selection_update_visual(&mut self, visual_pos: Point) {
        self.set_cursor_for_selection(self.cursor_move_to_visual_internal(self.cursor, visual_pos));
    }

    /// Moves the cursor to `logical_pos` and updates the selection to contain it.
    pub fn selection_update_logical(&mut self, logical_pos: Point) {
        self.set_cursor_for_selection(
            self.cursor_move_to_logical_internal(self.cursor, logical_pos),
        );
    }

    /// Moves the cursor by `delta` and updates the selection to contain it.
    pub fn selection_update_delta(&mut self, granularity: CursorMovement, delta: CoordType) {
        self.set_cursor_for_selection(self.cursor_move_delta_internal(
            self.cursor,
            granularity,
            delta,
        ));
    }

    /// Select the current word.
    pub fn select_word(&mut self) {
        let Range { start, end } = navigation::word_select(&self.buffer, self.cursor.offset);
        let beg = self.cursor_move_to_offset_internal(self.cursor, start);
        let end = self.cursor_move_to_offset_internal(beg, end);
        unsafe { self.set_cursor(end) };
        self.set_selection(Some(TextBufferSelection {
            beg: beg.logical_pos,
            end: end.logical_pos,
        }));
    }

    /// Select the current line.
    pub fn select_line(&mut self) {
        let beg = self.cursor_move_to_logical_internal(
            self.cursor,
            Point { x: 0, y: self.cursor.logical_pos.y },
        );
        let end = self
            .cursor_move_to_logical_internal(beg, Point { x: 0, y: self.cursor.logical_pos.y + 1 });
        unsafe { self.set_cursor(end) };
        self.set_selection(Some(TextBufferSelection {
            beg: beg.logical_pos,
            end: end.logical_pos,
        }));
    }

    /// Select the entire document.
    pub fn select_all(&mut self) {
        let beg = Default::default();
        let end = self.cursor_move_to_logical_internal(beg, Point::MAX);
        unsafe { self.set_cursor(end) };
        self.set_selection(Some(TextBufferSelection {
            beg: beg.logical_pos,
            end: end.logical_pos,
        }));
    }

    /// Starts a new selection, if there's none already.
    pub fn start_selection(&mut self) {
        if self.selection.is_none() {
            self.set_selection(Some(TextBufferSelection {
                beg: self.cursor.logical_pos,
                end: self.cursor.logical_pos,
            }));
        }
    }

    /// Destroy the current selection.
    pub fn clear_selection(&mut self) -> bool {
        let had_selection = self.selection.is_some();
        self.set_selection(None);
        had_selection
    }

    /// Find the next occurrence of the given `pattern` and select it.
    pub fn find_and_select(&mut self, pattern: &str, options: SearchOptions) -> icu::Result<()> {
        self.find_and_select_impl(pattern, options, SearchDirection::Forward)
    }

    /// Find the previous occurrence of the given `pattern` and select it.
    ///
    /// The search starts before the current selection, or before the cursor if there's none,
    /// and wraps around to the last occurrence in the document.
    pub fn find_and_select_prev(
        &mut self,
        pattern: &str,
        options: SearchOptions,
    ) -> icu::Result<()> {
        self.find_and_select_impl(pattern, options, SearchDirection::Backward)
    }

    fn find_and_select_impl(
        &mut self,
        pattern: &str,
        options: SearchOptions,
        direction: SearchDirection,
    ) -> icu::Result<()> {
        if let Some(search) = &mut self.search {
            let search = search.get_mut();
            // When the search input changes we must reset the search.
            if search.pattern != pattern || search.options != options {
                self.search = None;
            }

            // When transitioning from some search to no search, we must clear the selection.
            if pattern.is_empty()
                && let Some(TextBufferSelection { beg, .. }) = self.selection
            {
                self.cursor_move_to_logical(beg);
            }
        }

        if pattern.is_empty() {
            return Ok(());
        }

        let search = match &self.search {
            Some(search) => unsafe { &mut *search.get() },
            None => {
                let search = self.find_construct_search(pattern, options)?;
                self.search = Some(UnsafeCell::new(search));
                unsafe { &mut *self.search.as_ref().unwrap().get() }
            }
        };

        if search.buffer_generation != self.buffer.generation() {
            search.invalidate();
        }

        // If we previously searched through the entire document and found 0 matches,
        // then we can avoid searching again.
        if search.has_no_hits() {
            return Ok(());
        }

        // If the user didn't move the cursor since the last search, we continue from the
        // current hit. We use its actual range, because the selection is grapheme-aligned.
        let unchanged = self.selection_generation == search.selection_generation;
        let current = if unchanged { search.current.clone() } else { None };
        let resume_offset = if unchanged { search.resume_offset } else { None };
        search.resume_offset = None;

        let offset = match self.selection {
            Some(TextBufferSelection { beg, end }) => {
                self.cursor_move_to_logical_internal(self.cursor, beg.min(end)).offset
            }
            _ => self.cursor.offset,
        };

        let found = match (direction, current) {
            (SearchDirection::Forward, Some(current)) => {
                // Hits from one scan never overlap and a zero-width hit is never found twice.
                if current.is_empty() {
                    self.find_forward(search, current.start, false)?
                } else {
                    self.find_forward(search, current.end, true)?
                }
            }
            (SearchDirection::Forward, None) => {
                self.find_forward(search, resume_offset.unwrap_or(offset), true)?
            }
            (SearchDirection::Backward, current) => {
                self.find_backward(search, current.map_or(offset, |r| r.start))?
            }
        };

        self.find_select_hit(search, found);
        Ok(())
    }

    /// Find the next occurrence of the given `pattern` and replace it with `replacement`.
    pub fn find_and_replace(
        &mut self,
        pattern: &str,
        options: SearchOptions,
        replacement: &[u8],
    ) -> icu::Result<()> {
        // Editors traditionally replace the previous search hit, not the next possible one.
        if let Some(search) = &self.search {
            let search = unsafe { &mut *search.get() };
            // Only replace if there's a hit. If there's none, there's nothing to replace,
            // which is different from a zero-width hit.
            if search.selection_generation == self.selection_generation
                && search.buffer_generation == self.buffer.generation()
                && let Some(current) = search.current.clone()
            {
                let scratch = scratch_arena(None);
                let parsed_replacements =
                    Self::find_parse_replacement(&scratch, &mut *search, replacement);
                let replacement = self.find_fill_replacement(
                    search.options.use_regex,
                    &current,
                    &search.current_groups,
                    replacement,
                    &parsed_replacements,
                );

                self.undo_barrier();
                self.write_raw(&replacement);
                self.undo_barrier();

                // After replacing a zero-width match, advance past it so that find_and_select wraps to the
                // next match rather than finding the same anchor (e.g. `$`) again at the same line end.
                if current.is_empty() {
                    search.resume_offset =
                        Some(self.find_advance_past_zero_width(self.active_edit_off).unwrap_or(0));
                }
            }
        }

        self.find_and_select(pattern, options)
    }

    /// Find all occurrences of the given `pattern` and replace them with `replacement`.
    pub fn find_and_replace_all(
        &mut self,
        pattern: &str,
        options: SearchOptions,
        replacement: &[u8],
    ) -> icu::Result<()> {
        let scratch = scratch_arena(None);
        let mut search = self.find_construct_search(pattern, options)?;
        let mut offset = 0;
        let parsed_replacements = Self::find_parse_replacement(&scratch, &mut search, replacement);

        self.edit_begin_grouping();
        let result = loop {
            // Every replacement modifies the buffer, so we need to start a new scan each time.
            self.find_restart(&mut search, offset);
            match self.find_extend(&mut search) {
                Ok(true) => {}
                Ok(false) => break Ok(()),
                Err(err) => break Err(err),
            }
            let range = search.hits[0].clone();
            self.find_select_hit(&mut search, Some(0));
            let replacement = self.find_fill_replacement(
                search.options.use_regex,
                &range,
                &search.current_groups,
                replacement,
                &parsed_replacements,
            );

            self.undo_barrier();
            self.write_raw(&replacement);
            self.undo_barrier();

            // The `active_edit_off` points to the end of the last edit made by `write_raw()`.
            // This differs from the self.cursor.offset, if `write_raw()` did an `insert_final_newline`.
            offset = self.active_edit_off;

            // Avoid infinite loops when hitting zero-length matches
            // by advancing past the zero-length match location.
            //
            // This is technically not entirely correct. For instance imagine replacing
            // "^|f" with "x" in "foo". It should technically produce "xxoo", but I
            // found that other editors also do it wrong, so it can't matter too much.
            if range.is_empty() {
                offset = match self.find_advance_past_zero_width(offset) {
                    Some(next) => next,
                    None => break Ok(()),
                };
            }
        };
        self.edit_end_grouping();
        result
    }

    /// After replacing a zero-width match, compute the offset to resume
    /// searching from. Returns `None` if we're at the end of the buffer.
    fn find_advance_past_zero_width(&self, offset: usize) -> Option<usize> {
        let cursor = self.cursor_move_to_offset_internal(self.cursor, offset);
        let next = self.cursor_move_delta_internal(cursor, CursorMovement::Grapheme, 1);
        (next.offset > offset).then_some(next.offset)
    }

    fn find_construct_search(
        &self,
        pattern: &str,
        options: SearchOptions,
    ) -> icu::Result<ActiveSearch> {
        if pattern.is_empty() {
            return Err(icu::ILLEGAL_ARGUMENT_ERROR);
        }

        let sanitized_pattern = if options.whole_word && options.use_regex {
            Cow::Owned(format!(r"\b(?:{pattern})\b"))
        } else if options.whole_word {
            let mut p = String::with_capacity(pattern.len() + 16);
            p.push_str(r"\b");

            // Escape regex special characters.
            let b = unsafe { p.as_mut_vec() };
            for &byte in pattern.as_bytes() {
                match byte {
                    b'*' | b'?' | b'+' | b'[' | b'(' | b')' | b'{' | b'}' | b'^' | b'$' | b'|'
                    | b'\\' | b'.' => {
                        b.push(b'\\');
                        b.push(byte);
                    }
                    _ => b.push(byte),
                }
            }

            p.push_str(r"\b");
            Cow::Owned(p)
        } else {
            Cow::Borrowed(pattern)
        };

        let mut flags = icu::Regex::MULTILINE;
        if !options.match_case {
            flags |= icu::Regex::CASE_INSENSITIVE;
        }
        if !options.use_regex && !options.whole_word {
            flags |= icu::Regex::LITERAL;
        }

        // Move the start of the search to the start of the selection,
        // or otherwise to the current cursor position.

        let text = unsafe { icu::Text::new(self)? };
        let mut regex = unsafe { icu::Regex::new(&sanitized_pattern, flags, &text)? };
        let group_count = regex.group_count().max(0) as usize;

        Ok(ActiveSearch {
            pattern: pattern.to_string(),
            options,
            text,
            regex,
            buffer_generation: self.buffer.generation(),
            selection_generation: 0,
            group_count,
            hits: Vec::new(),
            hit_groups: Vec::new(),
            scan_origin: None,
            scan_truncated: false,
            scan_done: false,
            current: None,
            current_groups: Vec::new(),
            resume_offset: None,
        })
    }

    /// Starts a new scan at `offset`.
    fn find_restart(&self, search: &mut ActiveSearch, offset: usize) {
        if search.buffer_generation != self.buffer.generation() {
            unsafe { search.regex.set_text(&mut search.text, offset) };
            search.buffer_generation = self.buffer.generation();
        } else {
            search.regex.reset(offset);
        }

        search.hits.clear();
        search.hit_groups.clear();
        search.scan_origin = Some(offset);
        search.scan_truncated = false;
        search.scan_done = false;
    }

    /// Continues the current scan by one hit. Returns `false` if there are no more hits.
    fn find_extend(&self, search: &mut ActiveSearch) -> icu::Result<bool> {
        if search.scan_done {
            return Ok(false);
        }

        let Some(hit) = search.regex.next()? else {
            search.scan_done = true;
            return Ok(false);
        };

        if search.hits.len() >= ActiveSearch::MAX_HITS {
            let excess = search.hits.len() / 2;
            search.hits.drain(..excess);
            search.hit_groups.drain(..excess * search.group_count);
            search.scan_truncated = true;
        }

        search.hits.push(hit);
        for group in 1..=search.group_count {
            let range = search.regex.group(group as i32).unwrap_or(0..0);
            search.hit_groups.push(range);
        }
        Ok(true)
    }

    /// Finds the first hit that starts at or after `offset` (or strictly after it, if `inclusive` is false),
    /// wrapping around to the start of the buffer if needed. Returns its index in [`ActiveSearch::hits`].
    fn find_forward(
        &self,
        search: &mut ActiveSearch,
        offset: usize,
        inclusive: bool,
    ) -> icu::Result<Option<usize>> {
        let after = |r: &Range<usize>| if inclusive { r.start >= offset } else { r.start > offset };

        // The cached hits can be reused if they cover `offset`.
        // Otherwise, start a new scan from `offset`, like the user would expect.
        let covered = match search.scan_origin {
            Some(origin) => {
                let beg = if search.scan_truncated { search.hits[0].start } else { origin };
                let end = search.hits.last().map_or(origin, |r| r.end);
                beg <= offset && (search.scan_done || offset <= end)
            }
            None => false,
        };
        if !covered {
            self.find_restart(search, offset);
        }

        loop {
            let idx = search.hits.partition_point(|r| !after(r));
            if idx < search.hits.len() {
                return Ok(Some(idx));
            }
            if !self.find_extend(search)? {
                break;
            }
        }

        // Wrap around.
        if search.scan_origin != Some(0) || search.scan_truncated {
            self.find_restart(search, 0);
            self.find_extend(search)?;
        }
        Ok(if search.hits.is_empty() { None } else { Some(0) })
    }

    /// Finds the last hit that ends at or before `offset` (and starts before it),
    /// wrapping around to the end of the buffer if needed. Returns its index in [`ActiveSearch::hits`].
    ///
    /// ICU can only search forward and a regex can't be reset to an arbitrary offset without
    /// changing its hits (e.g. due to `\G`), so this scans from the start of the buffer.
    /// The hits are cached so that repeated calls don't rescan the buffer each time.
    fn find_backward(
        &self,
        search: &mut ActiveSearch,
        offset: usize,
    ) -> icu::Result<Option<usize>> {
        let before = |r: &Range<usize>| r.start < offset && r.end <= offset;

        // The cached hits can only be reused if they include the hits before `offset`.
        let covered = if search.scan_origin == Some(0) && !search.scan_truncated {
            true
        } else {
            search.hits.first().is_some_and(before)
        };
        if !covered {
            self.find_restart(search, 0);
        }

        // Scan until we've seen the first hit after `offset`.
        while search.hits.last().is_none_or(before) && self.find_extend(search)? {}

        let idx = search.hits.partition_point(before);
        if idx > 0 {
            return Ok(Some(idx - 1));
        }

        // Wrap around to the last hit in the buffer.
        while self.find_extend(search)? {}
        Ok(search.hits.len().checked_sub(1))
    }

    /// Selects the hit with the given index in [`ActiveSearch::hits`], or clears the selection if there's none.
    fn find_select_hit(&mut self, search: &mut ActiveSearch, idx: Option<usize>) {
        search.current_groups.clear();
        search.current = idx.map(|idx| {
            let n = search.group_count;
            search.current_groups.extend_from_slice(&search.hit_groups[idx * n..(idx + 1) * n]);
            search.hits[idx].clone()
        });

        search.selection_generation = if let Some(range) = &search.current {
            let beg = self.cursor_move_to_offset_internal(self.cursor, range.start);
            let end = self.cursor_move_to_offset_internal(beg, range.end);

            unsafe { self.set_cursor(end) };
            self.make_cursor_visible();

            self.set_selection(Some(TextBufferSelection {
                beg: beg.logical_pos,
                end: end.logical_pos,
            }))
        } else {
            self.set_selection(None)
        };
    }

    fn find_parse_replacement<'a>(
        arena: &'a Arena,
        search: &mut ActiveSearch,
        replacement: &[u8],
    ) -> BVec<'a, RegexReplacement<'a>> {
        let mut res = BVec::empty();

        if !search.options.use_regex {
            return res;
        }

        let group_count = search.regex.group_count();
        let mut text = BVec::empty();
        let mut text_beg = 0;

        loop {
            let mut off = memchr2(b'$', b'\\', replacement, text_beg);

            // Push the raw, unescaped text, if any.
            if text_beg < off {
                text.extend_from_slice(arena, &replacement[text_beg..off]);
            }

            // Unescape any escaped characters.
            while off < replacement.len() && replacement[off] == b'\\' {
                off += 2;

                // If this backslash is the last character (e.g. because
                // `replacement` is just 1 byte long, holding just b"\\"),
                // we can't unescape it. In that case, we map it to `b'\\'` here.
                // This results in us appending a literal backslash to the text.
                let ch = replacement.get(off - 1).map_or(b'\\', |&c| c);

                // Unescape and append the character.
                text.push(
                    arena,
                    match ch {
                        b'n' => b'\n',
                        b'r' => b'\r',
                        b't' => b'\t',
                        ch => ch,
                    },
                );
            }

            // Parse out a group number, if any.
            let mut group = -1;
            if off < replacement.len() && replacement[off] == b'$' {
                let mut beg = off;
                let mut end = off + 1;
                let mut acc = 0i32;
                let mut acc_bad = true;

                if end < replacement.len() {
                    let ch = replacement[end];

                    if ch == b'$' {
                        // Translate "$$" to "$".
                        beg += 1;
                        end += 1;
                    } else if ch.is_ascii_digit() {
                        // Parse "$1234" into 1234i32.
                        // If the number is larger than the group count,
                        // we flag `acc_bad` which causes us to treat it as text.
                        acc_bad = false;
                        while {
                            acc =
                                acc.wrapping_mul(10).wrapping_add((replacement[end] - b'0') as i32);
                            acc_bad |= acc > group_count;
                            end += 1;
                            end < replacement.len() && replacement[end].is_ascii_digit()
                        } {}
                    }
                }

                if !acc_bad {
                    group = acc;
                } else {
                    text.extend_from_slice(arena, &replacement[beg..end]);
                }

                off = end;
            }

            if !text.is_empty() {
                res.push(arena, RegexReplacement::Text(text));
                text = BVec::empty();
            }
            if group >= 0 {
                res.push(arena, RegexReplacement::Group(group));
            }

            text_beg = off;
            if text_beg >= replacement.len() {
                break;
            }
        }

        res
    }

    fn find_fill_replacement<'a>(
        &self,
        use_regex: bool,
        hit: &Range<usize>,
        groups: &[Range<usize>],
        replacement: &'a [u8],
        parsed_replacements: &[RegexReplacement],
    ) -> Cow<'a, [u8]> {
        if !use_regex {
            Cow::Borrowed(replacement)
        } else {
            let mut res = Vec::new();

            for replacement in parsed_replacements {
                match replacement {
                    RegexReplacement::Text(text) => res.extend_from_slice(text),
                    RegexReplacement::Group(group) => {
                        let range = match *group as usize {
                            0 => Some(hit),
                            group => groups.get(group - 1),
                        };
                        if let Some(range) = range {
                            self.buffer.extract_raw(range.clone(), &mut res, usize::MAX);
                        }
                    }
                }
            }

            Cow::Owned(res)
        }
    }

    fn measurement_config(&self) -> MeasurementConfig<'_> {
        MeasurementConfig::new(&self.buffer)
            .with_word_wrap_column(self.word_wrap_column)
            .with_tab_size(self.tab_size)
    }

    fn goto_line_start(&self, cursor: Cursor, y: CoordType) -> Cursor {
        let mut result = cursor;
        let mut seek_to_line_start = true;

        if y > result.logical_pos.y {
            while y > result.logical_pos.y {
                let chunk = self.read_forward(result.offset);
                if chunk.is_empty() {
                    break;
                }

                let (delta, line) = simd::lines_fwd(chunk, 0, result.logical_pos.y, y);
                result.offset += delta;
                result.logical_pos.y = line;
            }

            // If we're at the end of the buffer, we could either be there because the last
            // character in the buffer is genuinely a newline, or because the buffer ends in a
            // line of text without trailing newline. The only way to make sure is to seek
            // backwards to the line start again. But otherwise we can skip that.
            seek_to_line_start =
                result.offset == self.text_length() && result.offset != cursor.offset;
        }

        if seek_to_line_start {
            loop {
                let chunk = self.read_backward(result.offset);
                if chunk.is_empty() {
                    break;
                }

                let (delta, line) = simd::lines_bwd(chunk, chunk.len(), result.logical_pos.y, y);
                result.offset -= chunk.len() - delta;
                result.logical_pos.y = line;
                if delta > 0 {
                    break;
                }
            }
        }

        if result.offset == cursor.offset {
            return result;
        }

        result.logical_pos.x = 0;
        result.visual_pos.x = 0;
        result.visual_pos.y = result.logical_pos.y;
        result.column = 0;
        result.wrap_opp = false;

        if self.word_wrap_column > 0 {
            let upward = result.offset < cursor.offset;
            let (top, bottom) = if upward { (result, cursor) } else { (cursor, result) };

            let mut bottom_remeasured =
                self.measurement_config().with_cursor(top).goto_logical(bottom.logical_pos);

            // The second problem is that visual positions can be ambiguous. A single logical position
            // can map to two visual positions: One at the end of the preceding line in front of
            // a word wrap, and another at the start of the next line after the same word wrap.
            //
            // This, however, only applies if we go upwards, because only then `bottom ≅ cursor`,
            // and thus only then this `bottom` is ambiguous. Otherwise, `bottom ≅ result`
            // and `result` is at a line start which is never ambiguous.
            if upward {
                let a = bottom_remeasured.visual_pos.x;
                let b = bottom.visual_pos.x;
                bottom_remeasured.visual_pos.y = bottom_remeasured.visual_pos.y
                    + (a != 0 && b == 0) as CoordType
                    - (a == 0 && b != 0) as CoordType;
            }

            let mut delta = bottom_remeasured.visual_pos.y - top.visual_pos.y;
            if upward {
                delta = -delta;
            }

            result.visual_pos.y = cursor.visual_pos.y + delta;
        }

        result
    }

    fn cursor_move_to_offset_internal(&self, mut cursor: Cursor, offset: usize) -> Cursor {
        if offset == cursor.offset {
            return cursor;
        }

        // goto_line_start() is fast for seeking across lines _if_ line wrapping is disabled.
        // For backward seeking we have to use it either way, so we're covered there.
        // This implements the forward seeking portion, if it's approx. worth doing so.
        if self.word_wrap_column <= 0 && offset.saturating_sub(cursor.offset) > 1024 {
            // Replacing this with a more optimal, direct memchr() loop appears
            // to improve performance only marginally by another 2% or so.
            // Still, it's kind of "meh" looking at how poorly this is implemented...
            loop {
                let next = self.goto_line_start(cursor, cursor.logical_pos.y + 1);
                // Stop when we either ran past the target offset,
                // or when we hit the end of the buffer and `goto_line_start` backtracked to the line start.
                if next.offset > offset || next.offset <= cursor.offset {
                    break;
                }
                cursor = next;
            }
        }

        while offset < cursor.offset {
            cursor = self.goto_line_start(cursor, cursor.logical_pos.y - 1);
        }

        self.measurement_config().with_cursor(cursor).goto_offset(offset)
    }

    fn cursor_move_to_logical_internal(&self, mut cursor: Cursor, pos: Point) -> Cursor {
        let pos = Point { x: pos.x.max(0), y: pos.y.max(0) };

        if pos == cursor.logical_pos {
            return cursor;
        }

        // goto_line_start() is the fastest way for seeking across lines. As such we always
        // use it if the requested `.y` position is different. We still need to use it if the
        // `.x` position is smaller, but only because `goto_logical()` cannot seek backwards.
        if pos.y != cursor.logical_pos.y || pos.x < cursor.logical_pos.x {
            cursor = self.goto_line_start(cursor, pos.y);
        }

        self.measurement_config().with_cursor(cursor).goto_logical(pos)
    }

    fn cursor_move_to_visual_internal(&self, mut cursor: Cursor, pos: Point) -> Cursor {
        let pos = Point { x: pos.x.max(0), y: pos.y.max(0) };

        if pos == cursor.visual_pos {
            return cursor;
        }

        if self.word_wrap_column <= 0 {
            // Identical to the fast-pass in `cursor_move_to_logical_internal()`.
            if pos.y != cursor.visual_pos.y || pos.x < cursor.visual_pos.x {
                cursor = self.goto_line_start(cursor, pos.y);
            }
        } else {
            // `goto_visual()` can only seek forward, so we need to seek backward here if needed.
            // NOTE that this intentionally doesn't use the `Eq` trait of `Point`, because if
            // `pos.y == cursor.visual_pos.y` we don't need to go to `cursor.logical_pos.y - 1`.
            while pos.y < cursor.visual_pos.y {
                cursor = self.goto_line_start(cursor, cursor.logical_pos.y - 1);
            }
            if pos.y == cursor.visual_pos.y && pos.x < cursor.visual_pos.x {
                cursor = self.goto_line_start(cursor, cursor.logical_pos.y);
            }
        }

        self.measurement_config().with_cursor(cursor).goto_visual(pos)
    }

    fn cursor_move_delta_internal(
        &self,
        mut cursor: Cursor,
        granularity: CursorMovement,
        mut delta: CoordType,
    ) -> Cursor {
        if delta == 0 {
            return cursor;
        }

        let sign = if delta > 0 { 1 } else { -1 };

        match granularity {
            CursorMovement::Grapheme => {
                let start_x = if delta > 0 { 0 } else { CoordType::MAX };

                loop {
                    let target_x = cursor.logical_pos.x + delta;

                    cursor = self.cursor_move_to_logical_internal(
                        cursor,
                        Point { x: target_x, y: cursor.logical_pos.y },
                    );

                    // We can stop if we ran out of remaining delta
                    // (or perhaps ran past the goal; in either case the sign would've changed),
                    // or if we hit the beginning or end of the buffer.
                    delta = target_x - cursor.logical_pos.x;
                    if delta.signum() != sign
                        || (delta < 0 && cursor.offset == 0)
                        || (delta > 0 && cursor.offset >= self.text_length())
                    {
                        break;
                    }

                    cursor = self.cursor_move_to_logical_internal(
                        cursor,
                        Point { x: start_x, y: cursor.logical_pos.y + sign },
                    );

                    // We crossed a newline which counts for 1 grapheme cluster.
                    // So, we also need to run the same check again.
                    delta -= sign;
                    if delta.signum() != sign
                        || cursor.offset == 0
                        || cursor.offset >= self.text_length()
                    {
                        break;
                    }
                }
            }
            CursorMovement::Word => {
                let doc = &self.buffer as &dyn ReadableDocument;
                let mut offset = self.cursor.offset;

                while delta != 0 {
                    if delta < 0 {
                        offset = navigation::word_backward(doc, offset);
                    } else {
                        offset = navigation::word_forward(doc, offset);
                    }
                    delta -= sign;
                }

                cursor = self.cursor_move_to_offset_internal(cursor, offset);
            }
        }

        cursor
    }

    /// Moves the cursor to the given offset.
    pub fn cursor_move_to_offset(&mut self, offset: usize) {
        unsafe { self.set_cursor(self.cursor_move_to_offset_internal(self.cursor, offset)) }
    }

    /// Moves the cursor to the given logical position.
    pub fn cursor_move_to_logical(&mut self, pos: Point) {
        unsafe { self.set_cursor(self.cursor_move_to_logical_internal(self.cursor, pos)) }
    }

    /// Moves the cursor to the given visual position.
    pub fn cursor_move_to_visual(&mut self, pos: Point) {
        unsafe { self.set_cursor(self.cursor_move_to_visual_internal(self.cursor, pos)) }
    }

    /// Moves the cursor by the given delta.
    pub fn cursor_move_delta(&mut self, granularity: CursorMovement, delta: CoordType) {
        unsafe { self.set_cursor(self.cursor_move_delta_internal(self.cursor, granularity, delta)) }
    }

    /// Sets the cursor to the given position, and clears the selection.
    ///
    /// # Safety
    ///
    /// This function performs no checks that the cursor is valid. "Valid" in this case means
    /// that the TextBuffer has not been modified since you received the cursor from this class.
    pub unsafe fn set_cursor(&mut self, cursor: Cursor) {
        self.set_cursor_internal(cursor);
        self.undo_barrier();
        self.set_selection(None);
    }

    fn set_cursor_for_selection(&mut self, cursor: Cursor) {
        let beg = match self.selection {
            Some(TextBufferSelection { beg, .. }) => beg,
            None => self.cursor.logical_pos,
        };

        self.set_cursor_internal(cursor);
        self.undo_barrier();

        let end = self.cursor.logical_pos;
        self.set_selection(if beg == end { None } else { Some(TextBufferSelection { beg, end }) });
    }

    fn set_cursor_internal(&mut self, cursor: Cursor) {
        debug_assert!(cursor.offset <= self.text_length());
        debug_assert!(cursor.logical_pos.x >= 0);
        debug_assert!(cursor.logical_pos.y >= 0);
        debug_assert!(cursor.logical_pos.y <= self.stats.logical_lines);
        debug_assert!(cursor.visual_pos.x >= 0);
        debug_assert!(self.word_wrap_column <= 0 || cursor.visual_pos.x <= self.word_wrap_column);
        debug_assert!(cursor.visual_pos.y >= 0);
        debug_assert!(cursor.visual_pos.y <= self.stats.visual_lines);
        self.cursor = cursor;
    }

    /// Extracts a rectangular region of the text buffer and writes it to the framebuffer.
    /// The `destination` rect is framebuffer coordinates. The extracted region within this
    /// text buffer has the given `origin` and the same size as the `destination` rect.
    pub fn render(
        &mut self,
        origin: Point,
        destination: Rect,
        focused: bool,
        fb: &mut Framebuffer,
    ) -> Option<RenderResult> {
        if destination.is_empty() {
            return None;
        }

        let width = destination.width();
        let height = destination.height();
        let line_number_width = self.margin_width.max(3) as usize - 3;
        let text_width = width - self.margin_width;
        let mut visual_pos_x_max = 0;

        // Pick the cursor closer to the `origin.y`.
        let mut cursor = {
            let a = self.cursor;
            let b = self.cursor_for_rendering.unwrap_or_default();
            let da = (a.visual_pos.y - origin.y).abs();
            let db = (b.visual_pos.y - origin.y).abs();
            if da < db { a } else { b }
        };

        let [selection_beg, selection_end] = match self.selection {
            None => [Point::MIN, Point::MIN],
            Some(TextBufferSelection { beg, end }) => minmax(beg, end),
        };

        for y in 0..height {
            let scratch = scratch_arena(None);
            let mut line = BVec::empty();
            line.reserve(&*scratch, width as usize * 2);

            let visual_line = origin.y + y;
            let mut cursor_beg =
                self.cursor_move_to_visual_internal(cursor, Point { x: origin.x, y: visual_line });
            let cursor_end = self.cursor_move_to_visual_internal(
                cursor_beg,
                Point { x: origin.x + text_width, y: visual_line },
            );

            // Accelerate the next render pass by remembering where we started off.
            if y == 0 {
                self.cursor_for_rendering = Some(cursor_beg);
            }

            if line_number_width != 0 {
                if visual_line >= self.stats.visual_lines {
                    // Past the end of the buffer? Place "    | " in the margin.
                    // Since we know that we won't see line numbers greater than i64::MAX (9223372036854775807)
                    // any time soon, we can use a static string as the template (`MARGIN`) and slice it,
                    // because `line_number_width` can't possibly be larger than 19.
                    let off = 19 - line_number_width;
                    unsafe { std::hint::assert_unchecked(off < MARGIN_TEMPLATE.len()) };
                    line.extend_from_slice(&*scratch, &MARGIN_TEMPLATE[off..]);
                } else if self.word_wrap_column <= 0 || cursor_beg.logical_pos.x == 0 {
                    // Regular line? Place "123 | " in the margin.
                    arena_write_fmt!(
                        &*scratch,
                        line,
                        "{:1$} │ ",
                        cursor_beg.logical_pos.y + 1,
                        line_number_width
                    );
                } else {
                    // Wrapped line? Place " ... | " in the margin.
                    let number_width = (cursor_beg.logical_pos.y + 1).ilog10() as usize + 1;
                    arena_write_fmt!(
                        &*scratch,
                        line,
                        "{0:1$}{0:∙<2$} │ ",
                        "",
                        line_number_width - number_width,
                        number_width
                    );
                    // Blending in the background color will "dim" the indicator dots.
                    let left = destination.left;
                    let top = destination.top + y;
                    fb.blend_fg(
                        Rect {
                            left,
                            top,
                            right: left + line_number_width as CoordType,
                            bottom: top + 1,
                        },
                        fb.indexed_alpha(IndexedColor::Background, 1, 2),
                    );
                }
            }

            let mut selection_off = 0..0;

            // Figure out the selection range on this line, if any.
            if cursor_beg.visual_pos.y == visual_line
                && selection_beg <= cursor_end.logical_pos
                && selection_end >= cursor_beg.logical_pos
            {
                let mut cursor = cursor_beg;

                // By default, we assume the entire line is selected.
                let mut selection_pos_beg = 0;
                let mut selection_pos_end = COORD_TYPE_SAFE_MAX;
                selection_off.start = cursor_beg.offset;
                selection_off.end = cursor_end.offset;

                // The start of the selection is within this line. We need to update selection_beg.
                if selection_beg <= cursor_end.logical_pos
                    && selection_beg >= cursor_beg.logical_pos
                {
                    cursor = self.cursor_move_to_logical_internal(cursor, selection_beg);
                    selection_off.start = cursor.offset;
                    selection_pos_beg = cursor.visual_pos.x;
                }

                // The end of the selection is within this line. We need to update selection_end.
                if selection_end <= cursor_end.logical_pos
                    && selection_end >= cursor_beg.logical_pos
                {
                    cursor = self.cursor_move_to_logical_internal(cursor, selection_end);
                    selection_off.end = cursor.offset;
                    selection_pos_end = cursor.visual_pos.x;
                }

                let left = destination.left + self.margin_width - origin.x;
                let top = destination.top + y;
                let rect = Rect {
                    left: left + selection_pos_beg.max(origin.x),
                    top,
                    right: left + selection_pos_end.min(origin.x + text_width),
                    bottom: top + 1,
                };

                let mut bg = fb.indexed(IndexedColor::Foreground).oklab_blend(fb.indexed_alpha(
                    IndexedColor::BrightBlue,
                    1,
                    2,
                ));
                if !focused {
                    bg = bg.oklab_blend(fb.indexed_alpha(IndexedColor::Background, 1, 2));
                };
                let fg = fb.contrasted(bg);
                fb.blend_bg(rect, bg);
                fb.blend_fg(rect, fg);
            }

            // Nothing to do if the entire line is empty.
            if cursor_beg.offset != cursor_end.offset {
                // If we couldn't reach the left edge, we may have stopped short due to a wide glyph.
                // In that case we'll try to find the next character and then compute by how many
                // columns it overlaps the left edge (can be anything between 1 and 7).
                if cursor_beg.visual_pos.x < origin.x {
                    let cursor_next = self.cursor_move_to_logical_internal(
                        cursor_beg,
                        Point { x: cursor_beg.logical_pos.x + 1, y: cursor_beg.logical_pos.y },
                    );

                    if cursor_next.visual_pos.x > origin.x {
                        let overlap = cursor_next.visual_pos.x - origin.x;
                        debug_assert!((1..=7).contains(&overlap));
                        line.extend_from_slice(&*scratch, &TAB_WHITESPACE[..overlap as usize]);
                        cursor_beg = cursor_next;
                    }
                }

                let mut global_off = cursor_beg.offset;
                let mut cursor_line = cursor_beg;

                while global_off < cursor_end.offset {
                    let chunk = self.read_forward(global_off);
                    let chunk = &chunk[..chunk.len().min(cursor_end.offset - global_off)];
                    let mut off = 0;

                    while off < chunk.len() {
                        let beg = off;
                        off = memchr2(b' ', b'\t', chunk, off);

                        // Anything that isn't whitespace is copied as-is.
                        // The framebuffer takes care of sanitizing it.
                        line.extend_from_slice(&*scratch, &chunk[beg..off]);

                        while off < chunk.len() && matches!(chunk[off], b' ' | b'\t') {
                            let is_tab = chunk[off] == b'\t';
                            let global_off = global_off + off;
                            let visualize = selection_off.contains(&global_off);
                            let mut whitespace = TAB_WHITESPACE;
                            let mut prefix_add = 0;

                            if is_tab || visualize {
                                // We need the character's visual position in order to either compute the tab size,
                                // or set the foreground color of the visualizer, respectively.
                                // TODO: Doing this char-by-char is bad for performance.
                                cursor_line =
                                    self.cursor_move_to_offset_internal(cursor_line, global_off);
                            }

                            let tab_size =
                                if is_tab { self.tab_size_eval(cursor_line.column) } else { 1 };

                            if visualize {
                                // If the whitespace is part of the selection,
                                // we replace " " with "･" and "\t" with "￫".
                                (whitespace, prefix_add) = if is_tab {
                                    (VISUAL_TAB, VISUAL_TAB_PREFIX_ADD)
                                } else {
                                    (VISUAL_SPACE, VISUAL_SPACE_PREFIX_ADD)
                                };

                                // Make the visualized characters slightly gray.
                                let visualizer_rect = {
                                    let left = destination.left
                                        + self.margin_width
                                        + cursor_line.visual_pos.x
                                        - origin.x;
                                    let top = destination.top + cursor_line.visual_pos.y - origin.y;
                                    Rect { left, top, right: left + 1, bottom: top + 1 }
                                };
                                fb.blend_fg(
                                    visualizer_rect,
                                    fb.indexed_alpha(IndexedColor::Foreground, 1, 2),
                                );
                            }

                            line.extend_from_slice(
                                &*scratch,
                                &whitespace[..prefix_add + tab_size as usize],
                            );
                            off += 1;
                        }
                    }

                    global_off += chunk.len();
                }

                visual_pos_x_max = visual_pos_x_max.max(cursor_end.visual_pos.x);
            }

            fb.replace_text(destination.top + y, destination.left, destination.right, &line);

            cursor = cursor_end;
        }

        let logical_y_beg = self.cursor_for_rendering.unwrap().logical_pos.y;
        let logical_y_end = cursor.logical_pos.y + 1;
        self.render_apply_highlights(origin, destination, logical_y_beg..logical_y_end, fb);

        // Colorize the margin that we wrote above.
        if self.margin_width > 0 {
            let margin = Rect {
                left: destination.left,
                top: destination.top,
                right: destination.left + self.margin_width,
                bottom: destination.bottom,
            };
            fb.blend_fg(margin, StraightRgba::from_rgba(0x7f7f7f7f));
        }

        if self.ruler > 0 {
            let left = destination.left + self.margin_width + (self.ruler - origin.x).max(0);
            let right = destination.right;
            if left < right {
                fb.blend_bg(
                    Rect { left, top: destination.top, right, bottom: destination.bottom },
                    fb.indexed_alpha(IndexedColor::BrightRed, 1, 4),
                );
            }
        }

        if focused {
            let mut x = self.cursor.visual_pos.x;
            let mut y = self.cursor.visual_pos.y;

            if self.word_wrap_column > 0 && x >= self.word_wrap_column {
                // The line the cursor is on wraps exactly on the word wrap column which
                // means the cursor is invisible. We need to move it to the next line.
                x = 0;
                y += 1;
            }

            // Move the cursor into screen space.
            x += destination.left - origin.x + self.margin_width;
            y += destination.top - origin.y;

            let cursor = Point { x, y };
            let text = Rect {
                left: destination.left + self.margin_width,
                top: destination.top,
                right: destination.right,
                bottom: destination.bottom,
            };

            if text.contains(cursor) {
                fb.set_cursor(cursor, self.overtype);

                if self.line_highlight_enabled && selection_beg >= selection_end {
                    fb.blend_bg(
                        Rect {
                            left: destination.left,
                            top: cursor.y,
                            right: destination.right,
                            bottom: cursor.y + 1,
                        },
                        StraightRgba::from_rgba(0x7f7f7f7f),
                    );
                }
            }
        }

        Some(RenderResult { visual_pos_x_max })
    }

    fn render_apply_highlights(
        &mut self,
        origin: Point,
        destination: Rect,
        logical_y_range: Range<CoordType>,
        fb: &mut Framebuffer,
    ) {
        let Some(language) = self.language else {
            return;
        };

        let mut highlighter = Highlighter::new(&self.buffer, language);

        // Track cursor position for efficient offset-to-position conversions.
        // Start from the rendering cursor which is at the beginning of the visible area.
        let mut cursor = self.cursor_for_rendering.unwrap();

        // Visible vertical range in visual coordinates.
        let visible_top = origin.y;
        let visible_bottom = origin.y + destination.height();

        // Text area boundaries in screen coordinates (excluding margin).
        let text_left = destination.left + self.margin_width;
        let text_right = destination.right;

        for logical_y in logical_y_range {
            // Seek cursor to the start of this logical line for efficient lookups.
            // This is important because highlights are sorted by offset within
            // each logical line.
            cursor = self.goto_line_start(cursor, logical_y);

            let scratch = scratch_arena(None);
            let highlights =
                self.highlighter_cache.parse_line(&scratch, &mut highlighter, logical_y);

            for pair in highlights.windows(2) {
                let curr = &pair[0];
                let next = &pair[1];

                // Skip highlights with no visual effect.
                if curr.kind == HighlightKind::Other {
                    continue;
                }

                // Convert byte offsets to cursor positions. Since highlights are
                // sorted by offset, we chain from cursor -> beg -> end for efficiency.
                let beg = self.cursor_move_to_offset_internal(cursor, curr.start);
                let end = self.cursor_move_to_offset_internal(beg, next.start);
                cursor = end;

                let color = match curr.kind {
                    HighlightKind::Other => None,
                    HighlightKind::Comment => Some(IndexedColor::Green),
                    HighlightKind::Method => Some(IndexedColor::BrightYellow),
                    HighlightKind::String => Some(IndexedColor::BrightRed),
                    HighlightKind::Variable => Some(IndexedColor::BrightCyan),
                    HighlightKind::ConstantLanguage => Some(IndexedColor::BrightBlue),
                    HighlightKind::ConstantNumeric => Some(IndexedColor::BrightGreen),
                    HighlightKind::KeywordControl => Some(IndexedColor::BrightMagenta),
                    HighlightKind::KeywordOther => Some(IndexedColor::BrightBlue),
                    HighlightKind::KeywordPreprocessor => Some(IndexedColor::BrightBlue),
                    HighlightKind::MarkupBold => None,
                    HighlightKind::MarkupChanged => Some(IndexedColor::BrightBlue),
                    HighlightKind::MarkupDeleted => Some(IndexedColor::BrightRed),
                    HighlightKind::MarkupHeading => Some(IndexedColor::BrightBlue),
                    HighlightKind::MarkupInserted => Some(IndexedColor::BrightGreen),
                    HighlightKind::MarkupItalic => None,
                    HighlightKind::MarkupLink => None,
                    HighlightKind::MarkupList => Some(IndexedColor::BrightBlue),
                    HighlightKind::MarkupStrikethrough => None,
                    HighlightKind::MetaHeader => Some(IndexedColor::BrightBlue),
                    HighlightKind::StorageAnnotation => Some(IndexedColor::Cyan),
                    HighlightKind::StorageType => Some(IndexedColor::Cyan),
                };
                let attr = match curr.kind {
                    HighlightKind::MarkupBold => Some(Attributes::Bold),
                    HighlightKind::MarkupItalic => Some(Attributes::Italic),
                    HighlightKind::MarkupLink => Some(Attributes::Underlined),
                    HighlightKind::MarkupStrikethrough => Some(Attributes::Strikethrough),
                    _ => None,
                };

                // Handle the case where the highlight spans multiple visual lines
                // due to word wrapping. The range is [beg, end) in terms of offsets,
                // which maps to visual lines [beg.visual_pos.y, end.visual_pos.y].
                //
                // When beg and end are on the same visual line, we highlight
                // [beg.visual_pos.x, end.visual_pos.x).
                //
                // When they span multiple lines:
                // - First line: [beg.visual_pos.x, end_of_line)
                // - Middle lines: [0, end_of_line)
                // - Last line: [0, end.visual_pos.x)
                //
                // However, if end.visual_pos.x == 0, the last line has no content
                // to highlight (the span ends exactly at the line boundary).
                let visual_y_end = if end.visual_pos.x == 0 && end.visual_pos.y > beg.visual_pos.y {
                    // The span ends at position 0 of a new visual line, meaning
                    // it actually ends at the end of the previous visual line.
                    end.visual_pos.y - 1
                } else {
                    end.visual_pos.y
                };

                // Use min/max to skip visual lines outside the visible vertical range.
                for visual_y in
                    beg.visual_pos.y.max(visible_top)..(visual_y_end + 1).min(visible_bottom)
                {
                    let vis_left = if visual_y == beg.visual_pos.y {
                        beg.visual_pos.x
                    } else {
                        // Wrapped continuation lines start at visual x=0.
                        0
                    };
                    let vis_right = if visual_y == end.visual_pos.y {
                        end.visual_pos.x
                    } else {
                        // Line extends to the word wrap column or beyond.
                        COORD_TYPE_SAFE_MAX
                    };

                    // Convert to screen coordinates.
                    let screen_left = text_left + vis_left - origin.x;
                    let screen_right = (text_left + vis_right - origin.x).min(text_right);
                    let screen_y = destination.top + visual_y - origin.y;

                    // Create the target rectangle, clamped to the text area.
                    let rect = Rect {
                        left: screen_left.max(text_left),
                        top: screen_y,
                        right: screen_right,
                        bottom: screen_y + 1,
                    };

                    // Skip empty or invalid rectangles.
                    if rect.left >= rect.right {
                        continue;
                    }

                    if let Some(color) = color {
                        fb.blend_fg(rect, fb.indexed(color));
                    }
                    if let Some(attr) = attr {
                        fb.replace_attr(rect, Attributes::All, attr);
                    }
                }
            }
        }
    }

    pub fn cut(&mut self, clipboard: &mut Clipboard) {
        self.cut_copy(clipboard, true);
    }

    pub fn copy(&mut self, clipboard: &mut Clipboard) {
        self.cut_copy(clipboard, false);
    }

    fn cut_copy(&mut self, clipboard: &mut Clipboard, cut: bool) {
        let line_copy = !self.has_selection();
        let selection = self.extract_selection(cut);
        clipboard.write(selection);
        clipboard.write_was_line_copy(line_copy);
    }

    pub fn paste(&mut self, clipboard: &Clipboard, single_line: bool) {
        let data = clipboard.read();

        let data = if single_line {
            // Can't use `unicode::newlines_forward` because bracketed paste uses CR instead of LF/CRLF.
            let off = memchr2(b'\r', b'\n', data, 0);
            unicode::strip_newline(&data[..off])
        } else {
            data
        };

        if data.is_empty() {
            return;
        }

        let pos = self.cursor_logical_pos();
        let at = if clipboard.is_line_copy() {
            self.goto_line_start(self.cursor, pos.y)
        } else {
            self.cursor
        };

        self.write(data, at, true);

        if clipboard.is_line_copy() {
            self.cursor_move_to_logical(Point { x: pos.x, y: pos.y + 1 });
        }
    }

    /// Inserts the user input `text` at the current cursor position.
    /// Replaces tabs with whitespace if needed, etc.
    pub fn write_canon(&mut self, text: &[u8]) {
        self.write(text, self.cursor, false);
    }

    /// Inserts `text` as-is at the current cursor position.
    /// The only transformation applied is that newlines are normalized.
    pub fn write_raw(&mut self, text: &[u8]) {
        self.write(text, self.cursor, true);
    }

    fn write(&mut self, text: &[u8], at: Cursor, raw: bool) {
        let mut edit_begun = false;

        // If we have an active selection, writing an empty `text`
        // will still delete the selection. As such, we check this first.
        if let Some((beg, end)) = self.selection_range_internal(false) {
            self.edit_begin(HistoryType::Write, beg);
            self.edit_delete(end);
            self.set_selection(None);
            edit_begun = true;
        }

        // If the text is empty the remaining code won't do anything,
        // allowing us to exit early.
        if text.is_empty() {
            // ...we still need to end any active edit session though.
            if edit_begun {
                self.edit_end();
            }
            return;
        }

        if !edit_begun {
            self.edit_begin(HistoryType::Write, at);
        }

        let mut offset = 0;
        let scratch = scratch_arena(None);
        let mut newline_buffer = BString::empty();

        loop {
            // Can't use `unicode::newlines_forward` because bracketed paste uses CR instead of LF/CRLF.
            let offset_next = memchr2(b'\r', b'\n', text, offset);
            let line = &text[offset..offset_next];
            let column_before = self.cursor.logical_pos.x;

            // Write the contents of the line into the buffer.
            let mut line_off = 0;
            while line_off < line.len() {
                // Split the line into chunks of non-tabs and tabs.
                let mut plain = line;
                if !raw && !self.indent_with_tabs {
                    let end = memchr2(b'\t', b'\t', line, line_off);
                    plain = &line[line_off..end];
                }

                // Non-tabs are written as-is, because the outer loop already handles newline translation.
                self.edit_write(plain);
                line_off += plain.len();

                // Now replace tabs with spaces.
                while line_off < line.len() && line[line_off] == b'\t' {
                    let spaces = self.tab_size_eval(self.cursor.column);
                    let spaces = &TAB_WHITESPACE[..spaces as usize];
                    self.edit_write(spaces);
                    line_off += 1;
                }
            }

            if !raw && self.overtype {
                let delete = self.cursor.logical_pos.x - column_before;
                let end = self.cursor_move_to_logical_internal(
                    self.cursor,
                    Point { x: self.cursor.logical_pos.x + delete, y: self.cursor.logical_pos.y },
                );
                self.edit_delete(end);
            }

            offset += line.len();
            if offset >= text.len() {
                break;
            }

            // First, write the newline.
            newline_buffer.clear();
            newline_buffer.push_str(&*scratch, self.newline_format.as_str());

            if !raw {
                // We'll give the next line the same indentation as the previous one.
                // This block figures out how much that is. We can't reuse that value,
                // because "  a\n  a\n" should give the 3rd line a total indentation of 4.
                // Assuming your terminal has bracketed paste, this won't be a concern though.
                // (If it doesn't, use a different terminal.)
                let line_beg = self.goto_line_start(self.cursor, self.cursor.logical_pos.y);
                let limit = self.cursor.offset;
                let mut off = line_beg.offset;
                let mut newline_indentation = 0;

                'outer: while off < limit {
                    let chunk = self.read_forward(off);
                    let chunk = &chunk[..chunk.len().min(limit - off)];

                    for &c in chunk {
                        if c == b' ' {
                            newline_indentation += 1;
                        } else if c == b'\t' {
                            newline_indentation += self.tab_size_eval(newline_indentation);
                        } else {
                            break 'outer;
                        }
                    }

                    off += chunk.len();
                }

                // If tabs are enabled, add as many tabs as we can.
                if self.indent_with_tabs {
                    let tab_count = newline_indentation / self.tab_size;
                    newline_buffer.push_repeat(&*scratch, '\t', tab_count as usize);
                    newline_indentation -= tab_count * self.tab_size;
                }

                // If tabs are disabled, or if the indentation wasn't a multiple of the tab size,
                // add spaces to make up the difference.
                newline_buffer.push_repeat(&*scratch, ' ', newline_indentation as usize);
            }

            self.edit_write(newline_buffer.as_bytes());

            // Skip one CR/LF/CRLF.
            if offset >= text.len() {
                break;
            }
            if text[offset] == b'\r' {
                offset += 1;
            }
            if offset >= text.len() {
                break;
            }
            if text[offset] == b'\n' {
                offset += 1;
            }
            if offset >= text.len() {
                break;
            }
        }

        // POSIX mandates that all valid lines end in a newline.
        // This isn't all that common on Windows and so we have
        // `self.final_newline` to control this.
        //
        // In order to not annoy people with this, we only add a
        // newline if you just edited the very end of the buffer.
        if self.insert_final_newline
            && self.cursor.offset > 0
            && self.cursor.offset == self.text_length()
            && self.cursor.logical_pos.x > 0
        {
            let cursor = self.cursor;
            self.edit_write(self.newline_format.as_str().as_bytes());
            // Can't use `set_cursor_internal` here, because we haven't updated the line stats yet.
            self.cursor = cursor;
        }

        self.edit_end();
    }

    /// Deletes 1 grapheme cluster from the buffer.
    /// `cursor_movements` is expected to be -1 for backspace and 1 for delete.
    /// If there's a current selection, it will be deleted and `cursor_movements` ignored.
    /// The selection is cleared after the call.
    /// Deletes characters from the buffer based on a delta from the cursor.
    pub fn delete(&mut self, granularity: CursorMovement, delta: CoordType) {
        if delta == 0 {
            return;
        }

        let (beg, end) = match self.selection_range_internal(false) {
            Some(r) => r,
            None => {
                if (delta < 0 && self.cursor.offset == 0)
                    || (delta > 0 && self.cursor.offset >= self.text_length())
                {
                    // Nothing to delete.
                    return;
                }

                let beg = self.cursor;
                let end = self.cursor_move_delta_internal(beg, granularity, delta);
                if beg.offset == end.offset {
                    return;
                }

                (beg, end)
            }
        };

        self.edit_begin(HistoryType::Delete, beg);
        self.edit_delete(end);
        self.edit_end();

        self.set_selection(None);
    }

    /// Returns the logical position of the first character on this line.
    /// Return `.x == 0` if there are no non-whitespace characters.
    pub fn indent_end_logical_pos(&self) -> Point {
        let cursor = self.goto_line_start(self.cursor, self.cursor.logical_pos.y);
        let (chars, _) = self.measure_indent_internal(cursor.offset, CoordType::MAX);
        Point { x: chars, y: cursor.logical_pos.y }
    }

    /// Indents/unindents the current selection or line.
    pub fn indent_change(&mut self, direction: CoordType) {
        let selection = self.selection;
        let mut selection_beg = self.cursor.logical_pos;
        let mut selection_end = selection_beg;

        if let Some(TextBufferSelection { beg, end }) = &selection {
            selection_beg = *beg;
            selection_end = *end;
        }

        if direction >= 0 && self.selection.is_none_or(|sel| sel.beg.y == sel.end.y) {
            self.write_canon(b"\t");
            return;
        }

        self.edit_begin_grouping();

        let [first, last] = minmax(selection_beg, selection_end);
        // Just like in VS Code, if the selections ends at a line start, it is not included.
        let last_y = if last.x == 0 && last.y > first.y { last.y - 1 } else { last.y };

        for y in first.y..=last_y {
            self.cursor_move_to_logical(Point { x: 0, y });

            let line_start_offset = self.cursor.offset;
            let (curr_chars, curr_columns) =
                self.measure_indent_internal(line_start_offset, CoordType::MAX);

            self.cursor_move_to_logical(Point { x: curr_chars, y: self.cursor.logical_pos.y });

            let delta;

            if direction < 0 {
                // Unindent the line. If there's no indentation, skip.
                if curr_columns <= 0 {
                    continue;
                }

                let (prev_chars, _) = self.measure_indent_internal(
                    line_start_offset,
                    self.tab_size_prev_column(curr_columns),
                );

                delta = prev_chars - curr_chars;
                self.delete(CursorMovement::Grapheme, delta);
            } else {
                // Indent the line. `self.cursor` is already at the level of indentation.
                delta = self.tab_size_eval(curr_columns);
                self.write_canon(b"\t");
            }

            // As the lines get unindented, the selection should shift with them.
            if y == selection_beg.y {
                selection_beg.x += delta;
            }
            if y == selection_end.y {
                selection_end.x += delta;
            }
        }
        self.edit_end_grouping();

        // Move the cursor to the new end of the selection.
        self.set_cursor_internal(self.cursor_move_to_logical_internal(self.cursor, selection_end));

        // NOTE: If the selection was previously `None`,
        // it should continue to be `None` after this.
        self.set_selection(
            selection.map(|_| TextBufferSelection { beg: selection_beg, end: selection_end }),
        );
    }

    fn measure_indent_internal(
        &self,
        mut offset: usize,
        max_columns: CoordType,
    ) -> (CoordType, CoordType) {
        let mut chars = 0;
        let mut columns = 0;

        'outer: while columns < max_columns {
            let chunk = self.read_forward(offset);
            if chunk.is_empty() {
                break;
            }

            for &c in chunk {
                let next = match c {
                    b' ' => columns + 1,
                    b'\t' => columns + self.tab_size_eval(columns),
                    _ => break 'outer,
                };
                if next > max_columns {
                    break 'outer;
                }
                chars += 1;
                columns = next;
            }

            offset += chunk.len();
        }

        (chars, columns)
    }

    /// This is basically the backspace operation, the way editors typically want it:
    /// It unindents the line if the cursor is within the leading indentation.
    pub fn backspace_with_auto_unindent(&mut self, granularity: CursorMovement) {
        'unindent: {
            // If there's a selection backspace deletes it.
            if self.selection.is_some() {
                break 'unindent;
            }

            // If we're at a line start backspace deletes the newline.
            if self.cursor.logical_pos.x <= 0 {
                break 'unindent;
            }

            let line_start = self.goto_line_start(self.cursor, self.cursor.logical_pos.y);

            // Determine the position of the new (reduced) indentation.
            // For Backspace (Grapheme) it's one "tab", but for Ctrl+Backspace (Word) it's to the line start.
            let prev_column = if granularity == CursorMovement::Grapheme {
                self.tab_size_prev_column(self.cursor.column)
            } else {
                0 // Ctrl+Backspace (Word) = line start
            };
            let (from_pos, from_col) = self.measure_indent_internal(line_start.offset, prev_column);

            // Check if the cursor is within the leading indentation.
            // This continues the measurement where we left off, so there's some extra arithmetic involved.
            let (delta, _) = self.measure_indent_internal(
                line_start.offset + from_pos as usize,
                self.cursor.column - from_col,
            );
            if delta + from_pos < self.cursor.logical_pos.x {
                break 'unindent;
            }

            // Here would technically just do `self.delete(CursorMovement::Grapheme, -delta);`
            // but since we already got the `line_start`, etc., this is a bit more straightforward.
            let to = self.cursor;
            let from = if granularity == CursorMovement::Grapheme {
                self.cursor_move_to_logical_internal(
                    line_start,
                    Point { x: from_pos, y: line_start.logical_pos.y },
                )
            } else {
                line_start
            };
            self.edit_begin(HistoryType::Delete, from);
            self.edit_delete(to);
            self.edit_end();
            return;
        }

        // If we didn't perform an unindent, fall back to a regular backspace.
        self.delete(granularity, -1);
    }

    /// Displaces the current, cursor or the selection, line(s) in the given direction.
    pub fn move_selected_lines(&mut self, direction: MoveLineDirection) {
        let selection = self.selection;
        let cursor = self.cursor;

        // If there's no selection, we move the line the cursor is on instead.
        let [beg, end] = match self.selection {
            Some(s) => minmax(s.beg.y, s.end.y),
            None => [cursor.logical_pos.y, cursor.logical_pos.y],
        };

        // Check if this would be a no-op.
        if match direction {
            MoveLineDirection::Up => beg <= 0,
            MoveLineDirection::Down => end >= self.stats.logical_lines - 1,
        } {
            return;
        }

        let delta = match direction {
            MoveLineDirection::Up => -1,
            MoveLineDirection::Down => 1,
        };
        let (cut, paste) = match direction {
            MoveLineDirection::Up => (beg - 1, end),
            MoveLineDirection::Down => (end + 1, beg),
        };

        self.edit_begin_grouping();
        {
            // Let's say this is `MoveLineDirection::Up`.
            // In that case, we'll cut (remove) the line above the selection here...
            self.cursor_move_to_logical(Point { x: 0, y: cut });
            let line = self.extract_selection(true);

            // ...and paste it below the selection. This will then
            // appear to the user as if the selection was moved up.
            self.cursor_move_to_logical(Point { x: 0, y: paste });
            self.edit_begin(HistoryType::Write, self.cursor);
            // The `extract_selection` call can return an empty `Vec`),
            // if the `cut` line was at the end of the file. Since we want to
            // paste the line somewhere it needs a trailing newline at the minimum.
            //
            // Similarly, if the `paste` line is at the end of the file
            // and there's no trailing newline, we'll have failed to reach
            // that end in which case `logical_pos.y != past`.
            if line.is_empty() || self.cursor.logical_pos.y != paste {
                self.write_canon(b"\n");
            }
            if !line.is_empty() {
                self.write_raw(&line);
            }
            self.edit_end();
        }
        self.edit_end_grouping();

        // Shift the cursor and selection together with the moved lines.
        self.cursor_move_to_logical(Point {
            x: cursor.logical_pos.x,
            y: cursor.logical_pos.y + delta,
        });
        self.set_selection(selection.map(|mut s| {
            s.beg.y += delta;
            s.end.y += delta;
            s
        }));
    }

    /// Extracts the contents of the current selection.
    /// May optionally delete it, if requested. This is meant to be used for Ctrl+X.
    fn extract_selection(&mut self, delete: bool) -> Vec<u8> {
        let line_copy = !self.has_selection();
        let Some((beg, end)) = self.selection_range_internal(true) else {
            return Vec::new();
        };

        let mut out = Vec::new();
        self.buffer.extract_raw(beg.offset..end.offset, &mut out, 0);

        if delete && !out.is_empty() {
            self.edit_begin(HistoryType::Delete, beg);
            self.edit_delete(end);
            self.edit_end();
            self.set_selection(None);
        }

        // Line copies (= Ctrl+C when there's no selection) always end with a newline.
        if line_copy && !out.ends_with(b"\n") {
            out.replace_range(out.len().., self.newline_format.as_str().as_bytes());
        }

        out
    }

    /// Extracts the contents of the current selection the user made.
    /// This differs from `TextBuffer::extract_selection()` in that
    /// it does nothing if the selection was made by searching.
    pub fn extract_user_selection(&mut self, delete: bool) -> Option<Vec<u8>> {
        if !self.has_selection() {
            return None;
        }

        if let Some(search) = &self.search {
            let search = unsafe { &*search.get() };
            if search.selection_generation == self.selection_generation {
                return None;
            }
        }

        Some(self.extract_selection(delete))
    }

    /// Returns the current selection anchors, or `None` if there
    /// is no selection. The returned logical positions are sorted.
    pub fn selection_range(&self) -> Option<(Cursor, Cursor)> {
        self.selection_range_internal(false)
    }

    /// Returns the current selection anchors.
    ///
    /// If there's no selection and `line_fallback` is `true`,
    /// the start/end of the current line are returned.
    /// This is meant to be used for Ctrl+C / Ctrl+X.
    fn selection_range_internal(&self, line_fallback: bool) -> Option<(Cursor, Cursor)> {
        let [beg, end] = match self.selection {
            None if !line_fallback => return None,
            None => [
                Point { x: 0, y: self.cursor.logical_pos.y },
                Point { x: 0, y: self.cursor.logical_pos.y + 1 },
            ],
            Some(TextBufferSelection { beg, end }) => minmax(beg, end),
        };

        let beg = self.cursor_move_to_logical_internal(self.cursor, beg);
        let end = self.cursor_move_to_logical_internal(beg, end);

        if beg.offset < end.offset { Some((beg, end)) } else { None }
    }

    fn edit_begin_grouping(&mut self) {
        debug_assert!(self.active_edit_group.is_none());
        self.undo_barrier();
        self.active_edit_group = Some(ActiveEditGroupInfo {
            cursor_before: self.cursor.logical_pos,
            selection_before: self.selection,
            logical_lines_before: self.stats.logical_lines,
            generation_before: self.buffer.generation(),
        });
    }

    fn edit_end_grouping(&mut self) {
        self.active_edit_group = None;
        self.undo_barrier();
    }

    /// Starts a new edit operation.
    /// This is used for tracking the undo/redo history.
    fn edit_begin(&mut self, history_type: HistoryType, cursor: Cursor) {
        self.active_edit_depth += 1;
        if self.active_edit_depth > 1 {
            return;
        }

        let cursor_before = self.cursor;
        self.set_cursor_internal(cursor);

        self.redo_stack.clear();

        let (coalesces, previous_group) = if history_type != HistoryType::Other
            && history_type == self.last_history_type
            && let Some(entry) = self.undo_stack.last()
            && let HistoryEntry::Text(entry) = &*entry.borrow()
        {
            // Check if we can write directly into the last history entry.
            // This only works if the change is adjacent to the previous one.
            let coalesces = match history_type {
                HistoryType::Other => false,
                // Writes append at the replacement's end.
                HistoryType::Write => cursor.offset == entry.offset + entry.added.len(),
                HistoryType::Delete => entry.added.is_empty() && cursor.offset == entry.offset,
            };
            // Disjoint changes need separate entries, but inherit the same generation.
            let previous_group = (!coalesces).then_some(ActiveEditGroupInfo {
                cursor_before: entry.cursor_before,
                selection_before: entry.selection_before,
                logical_lines_before: entry.logical_lines_before,
                generation_before: entry.generation_before,
            });
            (coalesces, previous_group)
        } else {
            (false, None)
        };

        if !coalesces {
            self.last_history_type = history_type;
            let mut entry = TextHistoryEntry {
                cursor_before: cursor_before.logical_pos,
                selection_before: self.selection,
                logical_lines_before: self.stats.logical_lines,
                generation_before: self.buffer.generation(),
                offset: cursor.offset,
                logical_y: cursor.logical_pos.y,
                deleted: Vec::new(),
                added: Vec::new(),
            };

            // Explicit grouping (e.g. Replace All) takes precedence over implicit typing groups.
            if let Some(info) = self.active_edit_group.as_ref().or(previous_group.as_ref()) {
                entry.cursor_before = info.cursor_before;
                entry.selection_before = info.selection_before;
                entry.logical_lines_before = info.logical_lines_before;
                entry.generation_before = info.generation_before;
            }
            self.undo_stack.push(SemiRefCell::new(HistoryEntry::Text(entry)));
        }

        self.active_edit_off = cursor.offset;
    }

    /// Writes `text` into the buffer at the current cursor position.
    /// It records the change in the undo stack.
    fn edit_write(&mut self, text: &[u8]) {
        if text.is_empty() {
            return;
        }

        let logical_y_before = self.edit_logical_y();
        let (anchor, _) = self.edit_prepare(self.active_edit_off, text);

        // Copy the written portion into the undo entry.
        {
            let mut undo = self.undo_stack.last_mut().unwrap().borrow_mut();
            let HistoryEntry::Text(undo) = &mut *undo else { unreachable!() };
            undo.added.extend_from_slice(text);
        }

        // Write!
        self.buffer.replace(self.active_edit_off..self.active_edit_off, text);

        // Move self.cursor to the end of the newly written text. Can't use `self.set_cursor_internal`,
        // because we're still in the progress of recalculating the line stats.
        self.active_edit_off += text.len();
        self.cursor = self.cursor_move_to_offset_internal(anchor, self.active_edit_off);

        self.stats.logical_lines += self.edit_logical_y() - logical_y_before;
    }

    /// Deletes the text between the current edit position and `to`, in either direction.
    /// It records the change in the undo stack.
    fn edit_delete(&mut self, to: Cursor) {
        if self.active_edit_off == to.offset {
            return;
        }

        let backward = to.offset < self.active_edit_off;
        let (end, end_y) = if backward {
            let end = self.active_edit_off;
            let end_y = self.edit_logical_y();
            self.set_cursor_internal(to);
            self.active_edit_off = to.offset;
            (end, end_y)
        } else {
            (to.offset, to.logical_pos.y)
        };

        let logical_y_before = self.edit_logical_y();
        let (anchor, remeasure) = self.edit_prepare(end, b"");

        {
            let mut undo = self.undo_stack.last_mut().unwrap().borrow_mut();
            let HistoryEntry::Text(undo) = &mut *undo else { unreachable!() };

            // Direction determines how the bytes extend the contiguous replacement.
            if backward {
                assert!(undo.added.is_empty() && end == undo.offset);
                undo.offset = self.active_edit_off;
                undo.logical_y = logical_y_before;
            } else {
                assert_eq!(self.active_edit_off, undo.offset + undo.added.len());
            }

            self.buffer.extract_raw(
                self.active_edit_off..end,
                &mut undo.deleted,
                if backward { 0 } else { usize::MAX },
            );
        }
        // Delete the portion from the buffer by enlarging the gap.
        let count = end - self.active_edit_off;
        self.buffer.allocate_gap(self.active_edit_off, 0, count);

        self.stats.logical_lines += logical_y_before - end_y;
        if remeasure {
            self.cursor = self.cursor_move_to_offset_internal(anchor, self.active_edit_off);
        }
    }

    /// Finalizes the current edit operation
    /// and recalculates the line statistics.
    fn edit_end(&mut self) {
        self.active_edit_depth -= 1;
        debug_assert!(self.active_edit_depth >= 0);
        if self.active_edit_depth > 0 {
            return;
        }

        {
            let entry = self.undo_stack.last().unwrap().borrow();
            let HistoryEntry::Text(entry) = &*entry else {
                unreachable!();
            };
            debug_assert!(!entry.deleted.is_empty() || !entry.added.is_empty());
            self.highlighter_cache.invalidate_from(entry.logical_y);
        }

        self.edit_layout_finish();
        self.recalc_after_content_changed();
    }

    /// Returns the line at the exact edit offset, before any grapheme rounding of the cursor.
    ///
    /// E.g. let's say you have the text "\rX\n". That's 3 graphemes. Deleting "X" however joins the
    /// rest into the single "\r\n" grapheme and shifts the cursor to the next valid position after "\n".
    /// This causes edit_write/delete to believe a newline was written/deleted.
    /// CRLF is the only grapheme containing LF, so that's rather easy to account for.
    ///
    /// NOTE that it is necessary to call this before and after edits. This becomes relevant when e.g.
    /// deleting "X" from "\rX\n" and then writing "Y" in its place within a single edit operation.
    /// After deleting X, the cursor is on line 1, but the insertion offset is still on line 0.
    /// The final line delta must remain 0.
    fn edit_logical_y(&self) -> CoordType {
        let crossed_lf = self.active_edit_off < self.cursor.offset
            && self.read_backward(self.cursor.offset).last() == Some(&b'\n');
        self.cursor.logical_pos.y - (crossed_lf as CoordType)
    }

    /// Checks the boundaries exposed by a replacement, not the graphemes within `text`.
    fn edit_may_join(&self, beg: usize, end: usize, text: &[u8]) -> bool {
        let left = self.read_backward(beg);
        let right = self.read_forward(end);

        if text.is_empty() {
            // A nonempty deletion brings the surviving sides together.
            beg != end && unicode::graphemes_may_join(left, right)
        } else {
            unicode::graphemes_may_join(left, text) || unicode::graphemes_may_join(text, right)
        }
    }

    fn edit_prepare(&self, end: usize, text: &[u8]) -> (Cursor, bool) {
        let remeasure = self.active_edit_off != self.cursor.offset
            || self.edit_may_join(self.active_edit_off, end, text);

        let anchor = if remeasure {
            self.edit_line_start_for_offset(self.active_edit_off)
        } else {
            self.cursor
        };

        self.edit_word_wrap_layout_prepare(anchor, self.active_edit_off..end, text.len());

        (anchor, remeasure)
    }

    /// Returns a cursor positioned at the start of the line containing the given offset.
    #[cold]
    fn edit_line_start_for_offset(&self, offset: usize) -> Cursor {
        let mut line_start = self.cursor;
        while {
            line_start = self.goto_line_start(line_start, line_start.logical_pos.y - 1);
            line_start.offset > offset
        } {}
        line_start
    }

    /// Word wrap layouts can shift around before and after the changed location.
    /// This requires us to cache layout information for the affected lines.
    fn edit_word_wrap_layout_prepare(&self, cursor: Cursor, range: Range<usize>, inserted: usize) {
        if self.word_wrap_column > 0 {
            self.edit_word_wrap_layout_prepare_impl(cursor, range, inserted);
        }
    }

    #[cold]
    fn edit_word_wrap_layout_prepare_impl(
        &self,
        cursor: Cursor,
        range: Range<usize>,
        inserted: usize,
    ) {
        // Initialize only once the actual edit position is known, including for backspace.
        let mut info = self.active_edit_line_info.borrow_mut();
        let info = info.get_or_insert_with(|| {
            let safe_start = self.goto_line_start(cursor, cursor.logical_pos.y);
            let end = self.goto_line_start(cursor, cursor.logical_pos.y + 1);
            ActiveEditLineInfo {
                safe_start,
                height_before: end.visual_pos.y - safe_start.visual_pos.y,
                end_offset: end.offset,
            }
        });

        if range.end >= info.end_offset && info.end_offset < self.text_length() {
            // Only the prefix has changed so far. The extra suffix height is still original.
            let old_end = self.cursor_move_to_offset_internal(info.safe_start, info.end_offset);
            let removed_end = self.cursor_move_to_offset_internal(old_end, range.end);
            let new_end = self.cursor_move_to_logical_internal(
                removed_end,
                Point { x: 0, y: removed_end.logical_pos.y + 1 },
            );
            info.height_before += new_end.visual_pos.y - old_end.visual_pos.y;
            info.end_offset = new_end.offset;
        }

        info.end_offset = info.end_offset - range.len() + inserted;
    }

    /// Word wrap layouts can shift around before and after the changed location.
    /// This requires us to cache layout information for the affected lines.
    fn edit_layout_finish(&mut self) {
        if self.word_wrap_column > 0 {
            self.edit_word_wrap_layout_finish();
        } else {
            self.stats.visual_lines = self.stats.logical_lines;
        }
    }

    #[cold]
    fn edit_word_wrap_layout_finish(&mut self) {
        let info = self.active_edit_line_info.borrow_mut().take();
        let Some(info) = info else {
            return;
        };

        self.cursor =
            self.cursor_move_to_logical_internal(info.safe_start, self.cursor.logical_pos);
        let anchor =
            if self.cursor.offset <= info.end_offset { self.cursor } else { info.safe_start };
        let end = self.cursor_move_to_offset_internal(anchor, info.end_offset);
        let height_after = end.visual_pos.y - info.safe_start.visual_pos.y;
        self.stats.visual_lines += height_after - info.height_before;
    }

    /// Undo the last edit operation.
    pub fn undo(&mut self) {
        self.undo_redo(true);
    }

    /// Redo the last undo operation.
    pub fn redo(&mut self) {
        self.undo_redo(false);
    }

    fn undo_barrier(&mut self) {
        self.last_history_type = HistoryType::Other;
    }

    fn undo_redo(&mut self, undo: bool) {
        assert_eq!(self.active_edit_depth, 0, "cannot undo/redo during an edit session");
        self.undo_barrier();

        let buffer_generation = self.buffer.generation();
        let mut entry_buffer_generation = None;
        let mut damage_start = CoordType::MAX;

        loop {
            // Transfer the last entry from the undo stack to the redo stack or vice versa.
            {
                let (from, to) = if undo {
                    (&mut self.undo_stack, &mut self.redo_stack)
                } else {
                    (&mut self.redo_stack, &mut self.undo_stack)
                };

                // Only pop the entry if its buffer generation matches the previous one.
                let Some(g) = from.pop_if(|c| {
                    entry_buffer_generation.is_none_or(|g| g == c.borrow().generation_before())
                }) else {
                    break;
                };

                to.push(g);
            }

            let change = {
                let to = if undo { &self.redo_stack } else { &self.undo_stack };
                to.last().unwrap()
            };

            let text_changed = match &mut *change.borrow_mut() {
                HistoryEntry::Text(entry) => {
                    entry_buffer_generation = Some(entry.generation_before);

                    // Replay bytes at their exact offset, independently of grapheme cursor rounding.
                    let safe_cursor = if self.word_wrap_column <= 0
                        && self.cursor.offset <= entry.offset
                        && self.cursor.logical_pos.y == entry.logical_y
                        && !self.edit_may_join(
                            entry.offset,
                            entry.offset + entry.added.len(),
                            &entry.deleted,
                        ) {
                        self.cursor
                    } else {
                        self.goto_line_start(self.cursor, entry.logical_y)
                    };

                    damage_start = damage_start.min(entry.logical_y);

                    // Undo: Whatever was deleted is now added and vice versa.
                    mem::swap(&mut entry.deleted, &mut entry.added);

                    self.edit_word_wrap_layout_prepare(
                        safe_cursor,
                        entry.offset..entry.offset + entry.deleted.len(),
                        entry.added.len(),
                    );

                    self.buffer
                        .replace(entry.offset..entry.offset + entry.deleted.len(), &entry.added);

                    // Restore the logical count; visual layout uses the replacement's height delta.
                    mem::swap(&mut self.stats.logical_lines, &mut entry.logical_lines_before);

                    // Restore the previous selection.
                    mem::swap(&mut self.selection, &mut entry.selection_before);

                    // Pretend as if the buffer was never modified.
                    self.buffer.set_generation(entry.generation_before);
                    entry.generation_before = buffer_generation;

                    // Restore the previous cursor.
                    let cursor_before =
                        self.cursor_move_to_logical_internal(safe_cursor, entry.cursor_before);
                    entry.cursor_before = self.cursor.logical_pos;
                    // Can't use `set_cursor_internal` here, because we haven't updated the line stats yet.
                    self.cursor = cursor_before;

                    true
                }
                HistoryEntry::NewlineFormat(entry) => {
                    entry_buffer_generation = Some(entry.generation_before);

                    self.buffer.set_generation(entry.generation_before);
                    entry.generation_before = buffer_generation;
                    mem::swap(&mut self.newline_format, &mut entry.newline_format_before);
                    mem::swap(
                        &mut self.newline_normalization,
                        &mut entry.newline_normalization_before,
                    );

                    false
                }
            };

            if text_changed {
                self.edit_layout_finish();
            }
        }

        if damage_start == CoordType::MAX {
            // There weren't any undo/redo entries.
            return;
        }

        self.highlighter_cache.invalidate_from(damage_start);
        self.recalc_after_content_changed();
    }

    /// For interfacing with ICU.
    pub fn read_backward(&self, off: usize) -> &[u8] {
        self.buffer.read_backward(off)
    }

    /// For interfacing with ICU.
    pub fn read_forward(&self, off: usize) -> &[u8] {
        self.buffer.read_forward(off)
    }
}

pub enum Bom {
    None,
    UTF8,
    UTF16LE,
    UTF16BE,
    UTF32LE,
    UTF32BE,
    GB18030,
}

const BOM_MAX_LEN: usize = 4;

fn detect_bom(bytes: &[u8]) -> Option<&'static str> {
    if bytes.len() >= 4 {
        if bytes.starts_with(b"\xFF\xFE\x00\x00") {
            return Some("UTF-32LE");
        }
        if bytes.starts_with(b"\x00\x00\xFE\xFF") {
            return Some("UTF-32BE");
        }
        if bytes.starts_with(b"\x84\x31\x95\x33") {
            return Some("GB18030");
        }
    }
    if bytes.len() >= 3 && bytes.starts_with(b"\xEF\xBB\xBF") {
        return Some("UTF-8");
    }
    if bytes.len() >= 2 {
        if bytes.starts_with(b"\xFF\xFE") {
            return Some("UTF-16LE");
        }
        if bytes.starts_with(b"\xFE\xFF") {
            return Some("UTF-16BE");
        }
    }
    None
}

// We may be asked to write into an unbuffered file handle.
// This makes it crucial that we aren't writing tiny 4KiB chunks.
const BUF_WRITER_CAP: usize = 128 * KIBI; // In units, not bytes (multiply by 3).

/// Essentially a [`std::io::BufWriter`] but for [`Arena`].
struct BufWriter<'a> {
    file: &'a mut File,
    buf: &'a mut [MaybeUninit<u8>; BUF_WRITER_CAP],
    len: usize,
}

impl<'a> BufWriter<'a> {
    fn new(file: &'a mut File, buf: &'a mut [MaybeUninit<u8>; BUF_WRITER_CAP]) -> Self {
        Self { file, buf, len: 0 }
    }

    /// Returns `true` if the buffer is empty.
    fn is_empty(&self) -> bool {
        self.len == 0
    }

    /// Returns the remainder of the buffer.
    fn spare(&mut self) -> &mut [MaybeUninit<u8>] {
        &mut self.buf[self.len..]
    }

    /// Returns the remaining capacity of the buffer.
    fn spare_capacity(&self) -> usize {
        self.buf.len() - self.len
    }

    /// Advances the buffer by `n` bytes.
    fn advance(&mut self, n: usize) {
        assert!(n <= self.buf.len() - self.len);
        self.len += n;
    }

    /// Buffered write.
    fn write(&mut self, mut data: &[u8]) -> IoResult<()> {
        if data.is_empty() {
            return Ok(());
        }

        // Ensure we make good use of the existing buffer.
        // This avoids pathological cases like a 4 byte buffer followed
        // by a 128KiB write, followed by another 1 byte write.
        if self.len > 0 {
            let copy = self.spare_capacity().min(data.len());
            self.buf[self.len..self.len + copy].write_copy_of_slice(&data[..copy]);
            self.len += copy;

            data = &data[copy..];
            if data.is_empty() {
                return Ok(());
            }
        }

        self.flush()?;

        if data.len() >= self.buf.len() {
            // Huge chunk --> write to the file directly.
            self.file.write_all(data)?;
            Ok(())
        } else {
            // Write whatever is left into the now empty buffer.
            self.buf[..data.len()].write_copy_of_slice(data);
            self.len = data.len();
            Ok(())
        }
    }

    /// Flush the remainder. Does not flush the file.
    fn flush(&mut self) -> IoResult<()> {
        if self.len > 0 {
            self.file.write_all(unsafe { self.buf[..self.len].assume_init_ref() })?;
            self.len = 0;
        }
        Ok(())
    }
}

/// Wraps [`BufWriter`] to handle optional encoding conversion.
/// This is necessary to handle Rust's borrowing.
struct EncodingWriter<'a> {
    writer: BufWriter<'a>,
    converter: Option<icu::Converter<'a>>,
}

impl<'a> EncodingWriter<'a> {
    fn new(
        file: &'a mut File,
        buf: &'a mut [MaybeUninit<u8>; BUF_WRITER_CAP],
        converter: Option<icu::Converter<'a>>,
    ) -> Self {
        Self { writer: BufWriter::new(file, buf), converter }
    }

    /// Buffered write + encoding conversion.
    fn write(&mut self, data: &[u8]) -> IoResult<()> {
        if self.converter.is_some() { self.write_converted(data) } else { self.writer.write(data) }
    }

    /// Flush the ICU encoder and the writer.
    fn flush(&mut self) -> IoResult<()> {
        if self.converter.is_some() { self.flush_converted() } else { self.writer.flush() }
    }

    #[cold]
    fn write_converted(&mut self, mut data: &[u8]) -> IoResult<()> {
        while !data.is_empty() {
            data = self.convert_chunk(data)?;
        }
        Ok(())
    }

    #[cold]
    fn flush_converted(&mut self) -> IoResult<()> {
        loop {
            // TODO: This does an extra iteration, which we could avoid if we knew
            // whether `ucnv_convertEx` returned `U_BUFFER_OVERFLOW_ERROR` or not.
            _ = self.convert_chunk(&[])?;
            if self.writer.is_empty() {
                break;
            }
            self.writer.flush()?;
        }
        Ok(())
    }

    fn convert_chunk<'d>(&mut self, data: &'d [u8]) -> IoResult<&'d [u8]> {
        if self.writer.spare_capacity() < BUF_WRITER_CAP / 8 {
            self.writer.flush()?;
        }

        let c = unsafe { self.converter.as_mut().unwrap_unchecked() };
        let (in_advance, out_advance) = c.convert(data, self.writer.spare())?;
        self.writer.advance(out_advance);
        Ok(&data[in_advance..])
    }
}

#[cfg(test)]
mod tests {
    use std::io::{Read, Seek, SeekFrom, Write};

    use super::*;
    use crate::sys::memfd;

    fn prep_buffer(text: impl AsRef<[u8]>) -> TextBuffer {
        fn innert(text: &[u8]) -> TextBuffer {
            let mut buf = TextBuffer::new(false).unwrap();

            // `read_file` allows us to initialize the buffer with `text` as-is.
            if !text.is_empty() {
                let mut file = memfd().unwrap();
                file.write_all(text.as_ref()).unwrap();
                file.seek(SeekFrom::Start(0)).unwrap();
                assert!(buf.read_file(&mut file, Some("UTF-8")).is_ok());
            }

            // NOTE: `read_file` changes these settings, so we need to `read_file` first, then change them.
            buf.set_crlf(false);
            buf.set_insert_final_newline(false);
            buf.set_indent_with_tabs(false);
            buf.set_tab_size(4);
            buf
        }
        innert(text.as_ref())
    }

    fn buffer_stored_bytes(buf: &TextBuffer) -> Vec<u8> {
        let mut bytes = Vec::with_capacity(buf.text_length());
        while let chunk = buf.read_forward(bytes.len())
            && !chunk.is_empty()
        {
            bytes.extend_from_slice(chunk);
        }
        bytes
    }

    fn buffer_write_file_bytes(buf: &mut TextBuffer) -> Vec<u8> {
        let mut file = memfd().unwrap();
        assert!(buf.write_file(&mut file).is_ok());

        file.seek(SeekFrom::Start(0)).unwrap();

        let mut bytes = Vec::new();
        file.read_to_end(&mut bytes).unwrap();

        bytes
    }

    #[derive(Debug, PartialEq, Eq)]
    struct BufferState {
        text: Vec<u8>,
        cursor_offset: usize,
        cursor_pos: Point,
        selection: Option<TextBufferSelection>,
    }

    fn buffer_state(buf: &TextBuffer) -> BufferState {
        BufferState {
            text: buffer_stored_bytes(buf),
            cursor_offset: buf.cursor.offset,
            cursor_pos: buf.cursor.logical_pos,
            selection: buf.selection,
        }
    }

    #[track_caller]
    fn assert_layout(buf: &TextBuffer) {
        let text = buffer_stored_bytes(buf);
        let document = text.as_slice();
        let config = crate::unicode::MeasurementConfig::new(&document)
            .with_tab_size(buf.tab_size())
            .with_word_wrap_column(if buf.is_word_wrap_enabled() && buf.text_width() >= 2 {
                buf.text_width()
            } else {
                0
            });

        let end = config.clone().goto_logical(Point::MAX);
        assert_eq!(buf.logical_line_count(), end.logical_pos.y + 1, "logical line count");
        assert_eq!(buf.visual_line_count(), end.visual_pos.y + 1, "visual line count");

        let cursor = config.clone().goto_offset(buf.cursor_offset());
        assert_eq!(buf.cursor_offset(), cursor.offset, "cursor boundary");
        assert_eq!(buf.cursor_logical_pos(), cursor.logical_pos, "logical cursor");
        assert_eq!(buf.cursor.visual_pos, cursor.visual_pos, "visual cursor");
        assert_eq!(buf.cursor.column, cursor.column, "cursor column");
    }

    #[track_caller]
    fn assert_round_trip(buf: &mut TextBuffer, before: &BufferState, expected: impl AsRef<[u8]>) {
        #[track_caller]
        fn innert(buf: &mut TextBuffer, before: &BufferState, expected: &[u8]) {
            let after = buffer_state(buf);

            assert_eq!(after.text, expected);
            assert_layout(buf);

            // Doing two iterations ensures that undo<>redo really round-trips.
            for cycle in 0..2 {
                buf.undo();
                assert_eq!(&buffer_state(buf), before, "undo cycle {cycle}");
                assert_layout(buf);

                buf.redo();
                assert_eq!(buffer_state(buf), after, "redo cycle {cycle}");
                assert_layout(buf);
            }
        }

        innert(buf, before, expected.as_ref());
    }

    // Successive writes must remain one undo step even when they extend an existing grapheme.
    #[test]
    fn test_undo_redo_typing_run() {
        for (initial, offset, writes, expected) in [
            ("abcdef", 0, &["a", "b", "c"][..], "abcabcdef"),
            ("", 0, &["a", "\u{301}"][..], "a\u{301}"),
            ("a", 1, &["\u{301}", "b"][..], "a\u{301}b"),
            ("\u{1f469}", 4, &["\u{200d}", "\u{1f4bb}"][..], "\u{1f469}\u{200d}\u{1f4bb}"),
            ("", 0, &["\u{1f1fa}", "\u{1f1f8}"][..], "\u{1f1fa}\u{1f1f8}"),
        ] {
            let mut buf = prep_buffer(initial);
            buf.cursor_move_to_offset(offset);

            let before = buffer_state(&buf);
            for text in writes {
                buf.write_canon(text.as_bytes());
            }
            assert_round_trip(&mut buf, &before, expected);
        }
    }

    // Grapheme joins must leave word navigation usable both immediately after editing and after replay.
    #[test]
    fn test_joining_edits_preserve_word_navigation() {
        for (initial, offset, delete, insert, word_end) in [
            ("a\rX\nb\n", 2, 1, "", 4),
            ("a\n\u{301}z next", 1, 1, "", 4),
            ("\u{301}z next", 0, 0, "ab", 5),
            ("\u{1f469}\u{1f4bb} next", 4, 0, "\u{200d}", 16),
            ("\u{1f1fa}\u{1f1f8}\u{1f1ec}\u{1f1e7}", 8, 0, "\u{1f1e9}", 20),
        ] {
            let mut buf = prep_buffer(initial);
            buf.cursor_move_to_offset(offset);

            if delete != 0 {
                buf.delete(CursorMovement::Grapheme, delete);
            } else {
                buf.write_raw(insert.as_bytes());
            }

            let cursor = buf.cursor_offset();
            for _ in 0..2 {
                buf.cursor_move_to_offset(cursor);
                buf.cursor_move_delta(CursorMovement::Word, 1);
                assert_eq!(buf.cursor_offset(), word_end, "{initial:?}");

                buf.cursor_move_to_offset(cursor);
                buf.cursor_move_delta(CursorMovement::Word, -1);
                assert_eq!(buf.cursor_offset(), 0, "{initial:?}");

                buf.undo();
                buf.redo();
            }
        }
    }

    // Moving away from a joining edit must not change where history replays its bytes.
    #[test]
    fn test_undo_redo_after_cursor_movement() {
        let mut buf = prep_buffer("first\nabcdefghij\nlast");
        buf.cursor_move_to_offset(11);

        let before = buffer_state(&buf);
        buf.write_raw("\u{301}".as_bytes());

        for offset in [0, 9, 10, 11, 13, buf.text_length()] {
            buf.cursor_move_to_offset(offset);
            let after = buffer_state(&buf);

            buf.undo();
            assert_eq!(buffer_state(&buf), before);
            assert_layout(&buf);

            buf.redo();
            assert_eq!(buffer_state(&buf), after);
            assert_layout(&buf);
        }
    }

    // Deleting a separator can join its neighbors into a grapheme containing the original edit offset.
    #[test]
    fn test_undo_redo_joining_deletions() {
        for (prefix, removed, suffix) in [
            ("a", "\n", "\u{301}z"),
            ("a", "\r\n", "\u{301}z"),
            ("a\u{308}", "\n", "\u{301}z"),
            ("\u{1100}", "\n", "\u{1161}z"),
            ("\u{1f469}\u{200d}", "\n", "\u{1f4bb}z"),
            ("\u{1f1fa}", "\n", "\u{1f1f8}z"),
            ("\u{600}", "\n", "a"),
            ("\r", "X", "\nz"),
        ] {
            for backward in [false, true] {
                let initial = format!("{prefix}{removed}{suffix}");

                let mut buf = prep_buffer(&initial);
                let offset = prefix.len() + if backward { removed.len() } else { 0 };
                buf.cursor_move_to_offset(offset);

                let before = buffer_state(&buf);
                buf.delete(CursorMovement::Grapheme, if backward { -1 } else { 1 });
                assert_round_trip(&mut buf, &before, format!("{prefix}{suffix}"));
            }
        }
    }

    // The deletion phase may temporarily join graphemes or CRLF before insertion changes the layout again.
    #[test]
    fn test_undo_redo_joining_replacements_with_wrapping() {
        for (prefix, removed, suffix) in [("abcde", "\n", "\u{301}z"), ("abcde\r", "X", "\nz")] {
            for replacement in ["", "X", "\n", "X\nY"] {
                let initial = format!("{prefix}{removed}{suffix}");

                let mut buf = prep_buffer(&initial);
                buf.set_word_wrap(true);
                buf.set_width(4);
                buf.cursor_move_to_offset(prefix.len());
                buf.selection_update_offset(prefix.len() + removed.len());

                let before = buffer_state(&buf);
                buf.write_raw(replacement.as_bytes());
                assert_round_trip(&mut buf, &before, format!("{prefix}{replacement}{suffix}"));
            }
        }
    }

    // Insertions can change grapheme boundaries on either side, so history must retain exact byte offsets.
    #[test]
    fn test_undo_redo_joining_insertions_at_both_edges() {
        for (initial, offset, text, expected) in [
            ("\u{301}z", 0, "a\nb", "a\nb\u{301}z"),
            ("a\rb", 2, "\n", "a\r\nb"),
            ("a\u{308}z", 3, "\u{301}", "a\u{308}\u{301}z"),
            ("\u{301}z", 0, "ab", "ab\u{301}z"),
            ("\u{1f469}\u{1f4bb}z", 4, "\u{200d}", "\u{1f469}\u{200d}\u{1f4bb}z"),
            (
                "\u{1f1fa}\u{1f1f8}\u{1f1ec}\u{1f1e7}",
                8,
                "\u{1f1e9}",
                "\u{1f1fa}\u{1f1f8}\u{1f1e9}\u{1f1ec}\u{1f1e7}",
            ),
            ("az", 1, "\u{301}\n\u{600}", "a\u{301}\n\u{600}z"),
        ] {
            let mut buf = prep_buffer(initial);
            buf.cursor_move_to_offset(offset);

            let before = buffer_state(&buf);
            buf.write_raw(text.as_bytes());
            assert_round_trip(&mut buf, &before, expected);
        }
    }

    // Measuring malformed UTF-8 as replacement characters must not rewrite its original bytes in history.
    #[test]
    fn test_joining_edits_preserve_invalid_utf8() {
        let mut buf = prep_buffer([b'a', 0xE1, 0x80, b'z']);
        buf.cursor_move_to_offset(3);

        let before = buffer_state(&buf);
        buf.write_raw("\u{301}".as_bytes());
        assert_round_trip(&mut buf, &before, [b'a', 0xE1, 0x80, 0xCC, 0x81, b'z']);
    }

    // Typing resumes before the automatically inserted newline, making consecutive writes nonadjacent.
    #[test]
    fn test_undo_redo_automatic_final_newline() {
        for crlf in [false, true] {
            let mut buf = prep_buffer("");
            buf.set_crlf(crlf);
            buf.set_insert_final_newline(true);

            let initial = buffer_state(&buf);
            for text in [b"a", b"b", b"c"] {
                buf.write_canon(text);
            }
            assert_round_trip(&mut buf, &initial, if crlf { "abc\r\n" } else { "abc\n" });
        }
    }

    // A line paste inserts at the line start rather than at the end of the preceding typing edit.
    #[test]
    fn test_undo_redo_line_paste_after_typing() {
        let mut buf = prep_buffer("tail");
        buf.cursor_move_to_offset(2);

        let initial = buffer_state(&buf);
        buf.write_canon(b"x");

        let mut clipboard = crate::clipboard::Clipboard::default();
        clipboard.write(b"line\n".to_vec());
        clipboard.write_was_line_copy(true);

        buf.paste(&clipboard, false);
        assert_round_trip(&mut buf, &initial, "line\ntaxil");
    }

    // Crossing from 9 to 10 logical lines widens the line-number margin and changes the available wrap width.
    #[test]
    fn test_undo_redo_group_changes_wrap_width() {
        let initial = format!("{}abcdef", "\n".repeat(8));

        let mut buf = prep_buffer(&initial);
        buf.set_margin_enabled(true);
        buf.set_word_wrap(true);
        buf.set_width(8);

        let before = buffer_state(&buf);
        buf.find_and_replace_all("a", Default::default(), b"a\n").unwrap();
        assert_round_trip(&mut buf, &before, initial.as_str().replace('a', "a\n"));
    }

    // No-op edits must not discard a redo branch as a real edit would.
    #[test]
    fn test_empty_edits_preserve_redo() {
        let mut buf = prep_buffer("a");
        buf.cursor_move_to_offset(1);

        buf.write_raw(b"b");
        buf.undo();

        buf.write_raw(b"");
        buf.delete(CursorMovement::Grapheme, 0);

        buf.redo();
        assert_eq!(buffer_stored_bytes(&buf), b"ab");
    }

    // Grouped deletions must compose correctly across direction changes, newlines, and newly joined graphemes.
    #[test]
    fn test_undo_redo_deletion_run() {
        let cases: &[(&str, usize, &[CoordType], &str)] = &[
            ("abcdef", 3, &[-1, -1, -1], "def"),
            ("abcdef", 3, &[1, 1, 1], "abc"),
            ("abcdef", 3, &[-1, 1, -1], "aef"),
            ("abcdef", 3, &[1, -1, 1], "abf"),
            ("a\nb\nc", 4, &[-1, -1, -1], "ac"),
            ("first\nab\ncd", 11, &[-1, -1, -1, -1], "first\na"),
            ("a\r\nb\r\nc", 1, &[1, 1, 1], "ac"),
            ("a\u{301}\u{1f600}\u{754c}z", 0, &[1, 1, 1], "z"),
            ("a\u{301}\u{1f600}\u{754c}z", 10, &[-1, -1, -1], "z"),
            ("abc", 0, &[1, 1, 1, 1], ""),
            ("a\n\u{301}z", 1, &[1, 1], "a\u{301}"),
            ("a\n\u{301}z", 1, &[1, -1], "z"),
            ("a\n\u{301}z", 2, &[-1, 1], "a\u{301}"),
            ("a\n\u{301}z", 2, &[-1, -1], "z"),
            ("a\r\n\u{301}z\nq", 3, &[-1, 1, 1, -1], "q"),
        ];

        for &(initial, offset, deletes, expected) in cases {
            let mut buf = prep_buffer(initial);
            buf.set_crlf(initial.contains('\r'));
            buf.cursor_move_to_offset(offset);

            let before = buffer_state(&buf);
            for &delta in deletes {
                buf.delete(CursorMovement::Grapheme, delta);
                assert_layout(&buf);
            }
            assert_round_trip(&mut buf, &before, expected);
        }
    }

    // Auto-unindent followed by deleting the newline must remain one deletion group with correct wrapped layout.
    #[test]
    fn test_backspace_unindents_across_lines_in_one_undo() {
        let mut buf = prep_buffer("first\n    ");
        buf.set_word_wrap(true);
        buf.set_width(4);
        buf.cursor_move_to_logical(Point::MAX);

        let before = buffer_state(&buf);
        buf.backspace_with_auto_unindent(CursorMovement::Grapheme);
        assert_eq!(buffer_stored_bytes(&buf), b"first\n");

        buf.backspace_with_auto_unindent(CursorMovement::Grapheme);
        assert_round_trip(&mut buf, &before, "first");
    }

    // Replacing a multiline selection must restore both its original bytes and its selection direction on undo.
    #[test]
    fn test_undo_redo_selection_replacement() {
        for (crlf, beg, end, replacement, expected) in [
            (false, 0, 1, "", "\tata\nlast"),
            (false, 1, 0, "X", "\taXta\nlast"),
            (true, 0, 1, "longer\nreplacement\n", "\talonger\r\nreplacement\r\nta\r\nlast"),
            (false, 0, 1, "\u{754c}\u{1f600}", "\ta\u{754c}\u{1f600}ta\nlast"),
        ] {
            let initial = if crlf { "\talpha\r\nbeta\r\nlast" } else { "\talpha\nbeta\nlast" };

            let mut buf = prep_buffer(initial);
            buf.set_crlf(crlf);
            buf.cursor_move_to_logical(Point { x: 2, y: beg });
            buf.selection_update_logical(Point { x: 2, y: end });

            let before = buffer_state(&buf);
            buf.write_raw(replacement.as_bytes());
            assert!(!buf.has_selection());
            assert_round_trip(&mut buf, &before, expected);
        }
    }

    // Overtype history must combine inserted and displaced text even when writes cross newlines or extend past EOF.
    #[test]
    fn test_undo_redo_overtype() {
        let cases: &[(&str, &[&str], &str)] = &[
            ("abcdef", &["XY", "Z"], "aXYZef"),
            ("ab", &["XYZ", "!"], "aXYZ!"),
            ("abcdef", &["X\nY", "Z"], "aX\nYZef"),
            ("a\u{754c}\u{1f600}z", &["x", "y"], "axyz"),
        ];

        for &(initial, writes, expected) in cases {
            let mut buf = prep_buffer(initial);
            buf.set_overtype(true);
            buf.cursor_move_to_offset(1);

            let before = buffer_state(&buf);
            for text in writes {
                buf.write_canon(text.as_bytes());
            }
            assert_round_trip(&mut buf, &before, expected);
        }
    }

    // Cursor-separated edits must replay in order and stop changing state when either history stack is exhausted.
    #[test]
    fn test_undo_redo_multiple_steps() {
        let mut buf = prep_buffer("a\nb\nc");

        let first = buffer_state(&buf);
        buf.write_raw(b"prefix\n");
        buf.cursor_move_to_offset(10);

        let second = buffer_state(&buf);
        buf.write_raw(b"\nsuffix");
        buf.cursor_move_to_offset(3);

        let third = buffer_state(&buf);
        buf.write_raw(b"!");
        let last = buffer_state(&buf);
        assert_eq!(buffer_stored_bytes(&buf), b"pre!fix\na\nb\nsuffix\nc");

        for state in [&third, &second, &first, &first] {
            buf.undo();
            assert_eq!(&buffer_state(&buf), state);
            assert_layout(&buf);
        }

        for state in [&second, &third, &last, &last] {
            buf.redo();
            assert_eq!(&buffer_state(&buf), state);
            assert_layout(&buf);
        }
    }

    // Typing after undo must discard redo without merging into the older write at the branch point.
    #[test]
    fn test_undo_redo_branching() {
        let mut buf = prep_buffer("tail");
        buf.write_raw(b"a");
        buf.cursor_move_to_offset(1);

        let branch_point = buffer_state(&buf);
        buf.write_raw(b"b");

        buf.undo();
        assert_eq!(buffer_state(&buf), branch_point);

        buf.write_raw(b"x");
        buf.redo();
        assert_eq!(buffer_stored_bytes(&buf), b"axtail", "editing must discard the redo branch");
        assert_round_trip(&mut buf, &branch_point, "axtail");
    }

    // Replacements at separate matches must undo atomically despite changing lengths and subsequent match offsets.
    #[test]
    fn test_undo_redo_replace_all() {
        for (crlf, pattern, replacement, expected) in [
            (false, "cat", "lion", "lion\nlion lion\n"),
            (true, "cat", "", "\r\n \r\n"),
            (false, "^", ">", ">cat\n>cat cat\n"),
            (true, "(c)(at)", "$2$1", "atc\r\natc atc\r\n"),
        ] {
            let initial = if crlf { "cat\r\ncat cat\r\n" } else { "cat\ncat cat\n" };

            let mut buf = prep_buffer(initial);
            buf.set_crlf(crlf);
            buf.cursor_move_to_logical(Point { x: 1, y: 1 });

            let before = buffer_state(&buf);
            buf.find_and_replace_all(
                pattern,
                SearchOptions { use_regex: true, ..Default::default() },
                replacement.as_bytes(),
            )
            .unwrap();
            assert_round_trip(&mut buf, &before, expected);
        }
    }

    // Multiline indentation must undo atomically, preserving selection direction and excluding its final line-start endpoint.
    #[test]
    fn test_undo_redo_indentation() {
        for (initial, direction, beg, end, expected) in
            [("a\nb\nc", 1, 0, 2, "\ta\n\tb\nc"), ("\ta\n\tb\nc", -1, 2, 0, "a\nb\nc")]
        {
            let mut buf = prep_buffer(initial);
            buf.set_indent_with_tabs(true);
            buf.cursor_move_to_logical(Point { x: 0, y: beg });
            buf.selection_update_logical(Point { x: 0, y: end });

            let before = buffer_state(&buf);
            buf.indent_change(direction);
            assert_round_trip(&mut buf, &before, expected);
        }
    }

    // Moving selected lines combines a cut and paste that must replay as one edit with the selection restored.
    #[test]
    fn test_undo_redo_move_lines() {
        for (crlf, beg, end, direction, expected) in [
            (false, 1, 2, MoveLineDirection::Up, "bb\ncc\naa\ndd\n"),
            (true, 2, 1, MoveLineDirection::Down, "aa\r\ndd\r\nbb\r\ncc\r\n"),
        ] {
            let initial = if crlf { "aa\r\nbb\r\ncc\r\ndd\r\n" } else { "aa\nbb\ncc\ndd\n" };

            let mut buf = prep_buffer(initial);
            buf.set_crlf(crlf);
            buf.cursor_move_to_logical(Point { x: 1, y: beg });
            buf.selection_update_logical(Point { x: 1, y: end });

            let before = buffer_state(&buf);
            buf.move_selected_lines(direction);
            assert_round_trip(&mut buf, &before, expected);
        }
    }

    // History must measure with current wrapping and tab settings rather than restore layout cached during recording.
    #[test]
    fn test_undo_redo_uses_current_layout() {
        let mut buf = prep_buffer("\tabcdefghij\nlast");

        let before = buffer_state(&buf);
        buf.find_and_replace_all("a", Default::default(), b"\talpha\n").unwrap();
        let after = buffer_state(&buf);

        for (wrap, width, tab_size) in [(true, 4, 4), (true, 8, 8), (false, 20, 4)] {
            buf.set_word_wrap(wrap);
            buf.set_width(width);
            buf.set_tab_size(tab_size);

            buf.undo();
            assert_eq!(buffer_state(&buf), before);
            assert_layout(&buf);

            // Redo must not reuse layout from either recording or the preceding undo.
            buf.set_word_wrap(true);
            buf.set_width(6);
            buf.set_tab_size(2);

            buf.redo();
            assert_eq!(buffer_state(&buf), after);
            assert_layout(&buf);
        }
    }

    // Wrapped height accounting must cover the entire replaced range, including EOF with or without a final newline.
    #[test]
    fn test_undo_redo_multiline_replacement_with_wrapping() {
        for trailing_newline in [false, true] {
            for delete_to_eof in [false, true] {
                let mut original = "abcd\nefgh\nijkl\nmnop\nuntouched suffix".to_string();
                if trailing_newline {
                    original.push('\n');
                }

                let mut buf = prep_buffer(&original);
                buf.set_word_wrap(true);
                buf.set_width(4);
                buf.cursor_move_to_offset(1);
                let end = if delete_to_eof { original.len() } else { 17 };
                buf.selection_update_offset(end);

                let before = buffer_state(&buf);
                buf.write_raw(b"XX\n\tY");
                let expected = format!("aXX\n\tY{}", &original[end..]);
                assert_round_trip(&mut buf, &before, &expected);
            }
        }
    }

    // Newline-format history changes serialization without rewriting stored bytes and can restore mixed-ending output.
    #[test]
    fn test_undo_redo_newline_format() {
        for crlf in [false, true] {
            let normalized = if crlf { b"a\nb\nc".as_slice() } else { b"a\r\nb\r\nc" };

            let mut buf = prep_buffer(b"a\r\nb\nc");
            buf.set_crlf(crlf);
            buf.cursor_move_to_logical(Point { x: 1, y: 1 });
            buf.selection_update_logical(Point { x: 1, y: 2 });

            let initial = buffer_state(&buf);
            buf.normalize_newlines(!crlf);
            assert!(buf.is_dirty());
            assert_eq!(buffer_state(&buf), initial);
            assert_eq!(buf.is_crlf(), !crlf);
            assert_eq!(buffer_write_file_bytes(&mut buf), normalized);

            buf.undo();
            assert!(buf.is_dirty(), "undoing a saved format changes the next save");
            assert_eq!(buffer_state(&buf), initial);
            assert_eq!(buf.is_crlf(), crlf);
            assert_eq!(buffer_write_file_bytes(&mut buf), b"a\r\nb\nc");
            assert!(!buf.is_dirty());

            buf.redo();
            assert_eq!(buffer_state(&buf), initial);
            assert_eq!(buf.is_crlf(), !crlf);
            assert_eq!(buffer_write_file_bytes(&mut buf), normalized);

            // Repeating a preference must not insert an extra undo step.
            buf.normalize_newlines(!crlf);
            buf.undo();
            assert_eq!(buffer_write_file_bytes(&mut buf), b"a\r\nb\nc");
        }
    }

    // Format changes and text edits must remain separate history steps even when stored newline styles differ.
    #[test]
    fn test_newline_format_interleaves_with_text_history() {
        let mut buf = prep_buffer("tail");

        let initial = buffer_state(&buf);
        buf.write_raw(b"x\n");
        let first = buffer_state(&buf);

        buf.normalize_newlines(true);
        buf.write_raw(b"y\n");
        let last = buffer_state(&buf);
        assert_eq!(last.text, b"x\ny\r\ntail");

        buf.undo();
        assert_eq!(buffer_state(&buf), first);
        assert_eq!(buffer_write_file_bytes(&mut buf), b"x\r\ntail");

        buf.undo();
        assert_eq!(buffer_state(&buf), first);
        assert_eq!(buffer_write_file_bytes(&mut buf), b"x\ntail");

        buf.undo();
        assert_eq!(buffer_state(&buf), initial);
        assert!(!buf.is_crlf());

        buf.redo();
        assert_eq!(buffer_state(&buf), first);

        buf.redo();
        assert!(buf.is_crlf());

        buf.redo();
        assert_eq!(buffer_state(&buf), last);
        assert_eq!(buffer_write_file_bytes(&mut buf), b"x\r\ny\r\ntail");
        assert_layout(&buf);
    }

    // Requesting LF normalization is a real branching edit even when the restored insertion preference is already LF.
    #[test]
    fn test_changing_newline_format_discards_redo() {
        let mut buf = prep_buffer(b"a\r\nb\n");

        buf.normalize_newlines(true);
        buf.undo();

        buf.normalize_newlines(false);
        buf.redo();
        assert!(!buf.is_crlf());
        assert_eq!(buffer_write_file_bytes(&mut buf), b"a\nb\n");
    }

    #[test]
    fn test_replace_all_at_end_of_text() {
        for (final_newline, expected) in [(false, "FooFoo FooFoo"), (true, "FooFoo FooFoo\n")] {
            let mut buf = prep_buffer("foo foo");
            buf.set_insert_final_newline(final_newline);

            let before = buffer_state(&buf);
            buf.find_and_replace_all("foo", Default::default(), b"FooFoo").unwrap();
            assert_round_trip(&mut buf, &before, expected);
        }
    }

    #[test]
    fn test_replace_at_end_wraps_to_first_match() {
        let mut buf = prep_buffer("foo foo");
        buf.find_and_select("foo", Default::default()).unwrap();
        buf.find_and_select("foo", Default::default()).unwrap();
        buf.find_and_replace("foo", Default::default(), b"Foo").unwrap();

        assert_eq!(buffer_stored_bytes(&buf), b"foo Foo");
        let (beg, end) = buf.selection_range().unwrap();
        assert_eq!((beg.offset, end.offset), (0, 3));
    }

    // Replacing a zero-width line-end match must advance before searching again, including at the automatic final newline.
    #[test]
    fn test_replace_one_zero_width() {
        let mut buf = prep_buffer("a\nb\n");
        buf.set_insert_final_newline(true);

        for _ in 0..6 {
            buf.find_and_replace(
                "$",
                SearchOptions { use_regex: true, ..Default::default() },
                b"x",
            )
            .unwrap();
        }

        assert_eq!(buffer_stored_bytes(&buf), b"axx\nbxx\nx\n");
    }

    // Replace All must advance past zero-width matches rather than repeatedly replace the same line end.
    #[test]
    fn test_replace_all_zero_width() {
        let mut buf = prep_buffer("a\nb\n");
        buf.set_insert_final_newline(true);

        buf.find_and_replace_all(
            "$",
            SearchOptions { use_regex: true, ..Default::default() },
            b"x",
        )
        .unwrap();

        assert_eq!(buffer_stored_bytes(&buf), b"ax\nbx\nx\n");
    }

    #[test]
    fn test_find_prev_and_next_from_cursor() {
        let mut buf = prep_buffer("foo bar foo bar foo");
        buf.cursor_move_to_offset(9);
        for (prev, start) in [(true, 0), (true, 16), (true, 8), (false, 16), (false, 0)] {
            if prev {
                buf.find_and_select_prev("foo", Default::default()).unwrap();
            } else {
                buf.find_and_select("foo", Default::default()).unwrap();
            }
            let (beg, end) = buf.selection_range().unwrap();
            assert_eq!((beg.offset, end.offset), (start, start + 3));
        }
    }

    #[test]
    fn test_find_prev_after_edit() {
        let mut buf = prep_buffer("bar");
        buf.find_and_select_prev("foo", Default::default()).unwrap();
        assert!(!buf.has_selection());
        buf.write_raw(b"foo foo ");
        for expected in [4, 0] {
            buf.find_and_select_prev("foo", Default::default()).unwrap();
            assert_eq!(buf.selection_range().unwrap().0.offset, expected);
        }
    }

    // Replacing after searching backwards must use the capture groups of the selected hit, not of a later one.
    #[test]
    fn test_find_prev_then_replace_uses_selected_hit() {
        let mut buf = prep_buffer("foo1 foo2 foo3");
        let options = SearchOptions { use_regex: true, ..Default::default() };
        buf.cursor_move_to_offset(10);

        buf.find_and_select_prev(r"foo(\d)", options).unwrap();
        buf.find_and_replace(r"foo(\d)", options, b"$1").unwrap();
        assert_eq!(buffer_stored_bytes(&buf), b"foo1 2 foo3");
    }

    // Searching backwards over zero-width regex hits must step from one line end to the previous one.
    #[test]
    fn test_find_prev_zero_width() {
        let mut buf = prep_buffer("a\nbb\nccc");
        let options = SearchOptions { use_regex: true, ..Default::default() };

        for expected in [8, 4, 1, 8] {
            buf.find_and_select_prev("$", options).unwrap();
            assert_eq!(buf.cursor.offset, expected);
        }
        buf.find_and_select("$", options).unwrap();
        assert_eq!(buf.cursor.offset, 1);
    }

    // The hit that's selected when searching backwards must be the one that's replaced,
    // even if the regex finds a different hit when it's reset to its start (here: `\G`).
    #[test]
    fn test_find_prev_does_not_rematch() {
        let mut buf = prep_buffer("abc");
        let options = SearchOptions { use_regex: true, ..Default::default() };
        buf.cursor_move_to_offset(2);

        buf.find_and_select_prev(r"\G.|bc", options).unwrap();
        let (beg, end) = buf.selection_range().unwrap();
        assert_eq!((beg.offset, end.offset), (1, 2));

        buf.find_and_replace(r"\G.|bc", options, b"X").unwrap();
        assert_eq!(buffer_stored_bytes(&buf), b"aXc");
    }

    // Searching backwards must continue from the previous hit, not from the grapheme-aligned selection.
    #[test]
    fn test_find_prev_inside_grapheme() {
        let mut buf = prep_buffer("a\r\nb\r\nc");
        let options = SearchOptions { use_regex: true, ..Default::default() };
        buf.cursor_move_to_offset(7);

        for expected in [6, 3, 6] {
            buf.find_and_select_prev(r"\n", options).unwrap();
            assert_eq!(buf.cursor.offset, expected);
        }
    }

    // Replacing must do nothing if there's no hit, as opposed to a zero-width hit.
    #[test]
    fn test_replace_without_hit() {
        let mut buf = prep_buffer("bar");
        for _ in 0..4 {
            buf.find_and_replace("foo", Default::default(), b"X").unwrap();
        }
        assert_eq!(buffer_stored_bytes(&buf), b"bar");
    }

    // Searching backwards repeatedly must reuse the hits it found, instead of scanning from the start each time.
    #[test]
    fn test_find_prev_reuses_hits() {
        let mut buf = prep_buffer("foo\n".repeat(100));
        buf.cursor_move_to_offset(400);

        for i in (0..100).rev() {
            buf.find_and_select_prev("foo", Default::default()).unwrap();
            assert_eq!(buf.cursor.offset, i * 4 + 3);

            let search = unsafe { &*buf.search.as_ref().unwrap().get() };
            assert_eq!(search.scan_origin, Some(0));
            // The first search scans up to the cursor. All others only use cached hits.
            assert_eq!(search.hits.len(), 100);
        }

        buf.find_and_select_prev("foo", Default::default()).unwrap();
        assert_eq!(buf.cursor.offset, 399);
        buf.find_and_select("foo", Default::default()).unwrap();
        assert_eq!(buf.cursor.offset, 3);
    }

    // Searching backwards past the start of a truncated cache must scan again.
    #[test]
    fn test_find_prev_past_truncated_hits() {
        let n = ActiveSearch::MAX_HITS + 100;
        let mut buf = prep_buffer("a".repeat(n));
        buf.cursor_move_to_offset(n);

        buf.find_and_select_prev("a", Default::default()).unwrap();
        assert_eq!(buf.cursor.offset, n);
        assert!(unsafe { &*buf.search.as_ref().unwrap().get() }.scan_truncated);

        buf.cursor_move_to_offset(10);
        buf.find_and_select_prev("a", Default::default()).unwrap();
        assert_eq!(buf.cursor.offset, 10);
        buf.find_and_select_prev("a", Default::default()).unwrap();
        assert_eq!(buf.cursor.offset, 9);
        buf.find_and_select("a", Default::default()).unwrap();
        assert_eq!(buf.cursor.offset, 10);
    }
}
