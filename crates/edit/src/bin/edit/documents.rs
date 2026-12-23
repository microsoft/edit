// Copyright (c) Microsoft Corporation.
// Licensed under the MIT License.

use std::ffi::OsStr;
use std::fs::File;
use std::path::{Path, PathBuf};
use std::{fs, io};

use edit::buffer::{RcTextBuffer, TextBuffer};
use edit::helpers::{CoordType, Point};
use edit::lsh::{FILE_ASSOCIATIONS, Language, process_file_associations};
use edit::tui::{RcTextBufferView, TextBufferView};
use edit::{path, sys};

use crate::apperr;
use crate::settings::Settings;
use crate::state::DisplayablePathBuf;

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub struct InitialDocumentSettings {
    pub line_terminator_crlf: Option<bool>,
    pub output_encoding: Option<&'static str>,
    pub indent_with_tabs: Option<bool>,
    pub tab_width: Option<CoordType>,
}

impl InitialDocumentSettings {
    pub fn apply(&self, buffer: &mut TextBuffer) {
        if let Some(crlf) = self.line_terminator_crlf
            && buffer.is_crlf() != crlf
        {
            buffer.normalize_newlines(crlf);
        }
        if let Some(encoding) = self.output_encoding
            && buffer.encoding() != encoding
        {
            buffer.set_encoding(encoding);
        }
        if let Some(indent_with_tabs) = self.indent_with_tabs {
            buffer.set_indent_with_tabs(indent_with_tabs);
        }
        if let Some(tab_width) = self.tab_width {
            buffer.set_tab_size(tab_width);
        }
    }
}

pub struct Document {
    pub view: RcTextBufferView,
    pub path: Option<PathBuf>,
    pub dir: Option<DisplayablePathBuf>,
    pub filename: String,
    pub file_id: Option<sys::FileId>,
    pub new_file_counter: usize,
    pub language_override: Option<Option<&'static Language>>,
}

impl Document {
    pub fn save(&mut self, new_path: Option<PathBuf>) -> apperr::Result<()> {
        let path = new_path.as_deref().unwrap_or_else(|| self.path.as_ref().unwrap().as_path());
        let mut file = DocumentManager::open_for_writing(path)?;

        {
            let mut tb = self.view.buffer.borrow_mut();
            tb.write_file(&mut file)?;
        }

        if let Ok(id) = sys::file_id(None, path) {
            self.file_id = Some(id);
        }

        if let Some(path) = new_path {
            self.set_path(path);
        }

        Ok(())
    }

    pub fn reread(&mut self, encoding: Option<&'static str>) -> apperr::Result<()> {
        let path = self.path.as_ref().unwrap().as_path();
        let mut file = DocumentManager::open_for_reading(path)?;

        {
            let mut tb = self.view.buffer.borrow_mut();
            tb.read_file(&mut file, encoding)?;
        }

        if let Ok(id) = sys::file_id(None, path) {
            self.file_id = Some(id);
        }

        Ok(())
    }

    fn set_path(&mut self, path: PathBuf) {
        let filename = path.file_name().unwrap_or_default().to_string_lossy().into_owned();
        let dir = path.parent().map(ToOwned::to_owned).unwrap_or_default();

        self.filename = filename;
        self.dir = Some(DisplayablePathBuf::from_path(dir));
        self.path = Some(path);

        self.view.buffer.borrow_mut().set_ruler(if self.filename == "COMMIT_EDITMSG" {
            72
        } else {
            0
        });
        self.update_language();
    }

    pub fn auto_detect_language(&mut self) {
        self.language_override = None;
        self.update_language();
    }

    pub fn override_language(&mut self, lang: Option<&'static Language>) {
        self.language_override = Some(lang);
        self.update_language();
    }

    fn update_language(&mut self) {
        self.view.buffer.borrow_mut().set_language(self.get_language());
    }

    fn get_language(&self) -> Option<&'static Language> {
        if let Some(lang) = self.language_override {
            return lang;
        }

        if let Some(path) = &self.path {
            let settings = Settings::borrow();
            if let Some(lang) = process_file_associations(&settings.file_associations, path) {
                return Some(lang);
            }
            if let Some(lang) = process_file_associations(FILE_ASSOCIATIONS, path) {
                return Some(lang);
            }
        }

        None
    }

    /// Moves the cursor to a 1-based line/char position.
    /// A negative line counts backwards from the end
    /// of the document, e.g. -1 is the last line.
    pub fn cursor_move_to_goto(&self, goto: Point) {
        let mut tb = self.view.buffer.borrow_mut();
        let x = goto.x.saturating_sub(1);
        let y = if goto.y < 0 {
            tb.logical_line_count().saturating_add(goto.y)
        } else {
            goto.y.saturating_sub(1)
        };
        tb.cursor_move_to_logical(Point { x, y });
    }
}

#[derive(Default)]
pub struct DocumentManager {
    list: Vec<Document>,
    initial_settings: InitialDocumentSettings,
}

impl DocumentManager {
    pub fn set_initial_settings(&mut self, settings: InitialDocumentSettings) {
        self.initial_settings = settings;
    }

    pub fn initial_settings(&self) -> InitialDocumentSettings {
        self.initial_settings
    }

    #[inline]
    pub fn len(&self) -> usize {
        self.list.len()
    }

    #[inline]
    pub fn active(&self) -> Option<&Document> {
        self.list.last()
    }

    #[inline]
    pub fn active_mut(&mut self) -> Option<&mut Document> {
        self.list.last_mut()
    }

    pub fn update_active<F: FnMut(&Document) -> bool>(&mut self, mut func: F) -> bool {
        let Some(idx) = self.list.iter().rposition(&mut func) else {
            return false;
        };

        // Already active (= last) document matched? Nothing to do.
        if idx == self.list.len() - 1 {
            return false;
        }

        // Otherwise, move the matched document to the end of the list so it becomes active.
        // Uses unsafe, because `rotate_left()` is horrendously bad with -Copt-level=s
        // (it's really almost comical) and I just don't tolerate that.
        // If I'm dead and you're looking to rewrite this use `list.push(list.remove(idx))`.
        unsafe {
            let beg = self.list.as_mut_ptr();
            let doc = beg.add(idx);
            let last = beg.add(self.list.len() - 1);
            let amount = self.list.len() - idx - 1;
            let mut temp = std::mem::MaybeUninit::<Document>::uninit();

            // Make a backup of the document
            std::ptr::copy_nonoverlapping(doc, temp.as_mut_ptr(), 1);
            // Shift the rest to the front
            std::ptr::copy(doc.add(1), doc, amount);
            // Move the backup to the end
            std::ptr::copy_nonoverlapping(temp.as_ptr(), last, 1);
        }

        true
    }

    pub fn remove_active(&mut self) {
        self.list.pop();
    }

    pub fn add_untitled(&mut self) -> apperr::Result<&mut Document> {
        let buffer = Self::create_buffer()?;
        {
            let mut tb = buffer.borrow_mut();
            self.initial_settings.apply(&mut tb);
            tb.mark_as_clean();
        }
        let mut doc = Document {
            view: TextBufferView::new_rc(buffer),
            path: None,
            dir: Default::default(),
            filename: Default::default(),
            file_id: None,
            new_file_counter: 0,
            language_override: None,
        };
        self.gen_untitled_name(&mut doc);

        // In the future this could use push_mut, but it's unstable right now. As usual.
        self.list.push(doc);
        Ok(self.list.last_mut().unwrap())
    }

    pub fn gen_untitled_name(&self, doc: &mut Document) {
        let mut new_file_counter = 0;
        for doc in &self.list {
            new_file_counter = new_file_counter.max(doc.new_file_counter);
        }
        new_file_counter += 1;

        doc.filename = format!("Untitled-{new_file_counter}.txt");
        doc.new_file_counter = new_file_counter;
    }

    pub fn add_file_path(&mut self, path: &Path) -> apperr::Result<&mut Document> {
        let path = path::normalize(path);

        let mut file = match File::open(&path) {
            Ok(file) => Some(file),
            Err(err) if err.kind() == io::ErrorKind::NotFound => None,
            Err(err) => return Err(err.into()),
        };

        let file_id = if file.is_some() { Some(sys::file_id(file.as_ref(), &path)?) } else { None };

        // Check if the file is already open.
        if file_id.is_some() && self.update_active(|doc| doc.file_id == file_id) {
            let doc = self.active_mut().unwrap();
            return Ok(doc);
        }

        let buffer = Self::create_buffer()?;
        {
            let mut tb = buffer.borrow_mut();
            if let Some(file) = &mut file {
                tb.read_file(file, None)?;
            }
            self.initial_settings.apply(&mut tb);
            if file.is_none() {
                tb.mark_as_clean();
            }
        }

        let mut doc = Document {
            view: TextBufferView::new_rc(buffer),
            path: None,
            dir: None,
            filename: Default::default(),
            file_id,
            new_file_counter: 0,
            language_override: None,
        };
        doc.set_path(path);

        if let Some(active) = self.active()
            && active.path.is_none()
            && active.file_id.is_none()
            && !active.view.buffer.borrow().is_dirty()
        {
            // If the current document is a pristine Untitled document with no
            // name and no ID, replace it with the new document.
            self.remove_active();
        }

        self.list.push(doc);
        Ok(self.list.last_mut().unwrap())
    }

    pub fn reflow_all(&self) {
        for doc in &self.list {
            let mut tb = doc.view.buffer.borrow_mut();
            tb.reflow();
        }
    }

    pub fn open_for_reading(path: &Path) -> apperr::Result<File> {
        File::open(path).map_err(apperr::Error::from)
    }

    pub fn open_for_writing(path: &Path) -> apperr::Result<File> {
        // Error handling for directory creation and file writing

        // It is worth doing an existence check because it is significantly
        // faster than calling mkdir() and letting it fail (at least on Windows).
        if let Some(parent) = path.parent()
            && !parent.exists()
        {
            fs::create_dir_all(parent)?;
        }

        File::create(path).map_err(apperr::Error::from)
    }

    fn create_buffer() -> apperr::Result<RcTextBuffer> {
        let buffer = TextBuffer::new_rc(false)?;
        {
            let mut tb = buffer.borrow_mut();
            tb.set_insert_final_newline(!cfg!(windows)); // As mandated by POSIX.
            tb.set_margin_enabled(true);
            tb.set_line_highlight_enabled(true);
        }
        Ok(buffer)
    }
}

/// Parse a filename in the form of "filename:line:char".
/// Returns the filename and the [`Document::cursor_move_to_goto`] coordinates.
pub fn parse_filename_goto(path: &Path) -> (&Path, Option<Point>) {
    fn parse(s: &[u8]) -> Option<CoordType> {
        let (negative, digits) = match s {
            [b'-', rest @ ..] => (true, rest),
            _ => (false, s),
        };
        if digits.is_empty() {
            return None;
        }

        let mut num: CoordType = 0;
        for &b in digits {
            if !b.is_ascii_digit() {
                return None;
            }
            let digit = (b - b'0') as CoordType;
            num = num.checked_mul(10)?.checked_add(digit)?;
        }
        Some(if negative { -num } else { num })
    }

    fn find_colon_rev(bytes: &[u8], offset: usize) -> Option<usize> {
        (0..offset.min(bytes.len())).rev().find(|&i| bytes[i] == b':')
    }

    let bytes = path.as_os_str().as_encoded_bytes();
    let colend = match find_colon_rev(bytes, bytes.len()) {
        // Reject filenames that would result in an empty filename after stripping off the :line:char suffix.
        // For instance, a filename like ":123:456" will not be processed by this function.
        Some(colend) if colend > 0 => colend,
        _ => return (path, None),
    };

    let last = match parse(&bytes[colend + 1..]) {
        Some(last) => last,
        None => return (path, None),
    };
    let mut len = colend;
    let mut goto = Point { x: 1, y: last };

    // Counting backwards is only supported for lines,
    // so a negative `last` rules out a char position.
    if last >= 0
        && let Some(colbeg) = find_colon_rev(bytes, colend)
        // Same here: Don't allow empty filenames.
        && colbeg != 0
        && let Some(first) = parse(&bytes[colbeg + 1..colend])
    {
        len = colbeg;
        goto = Point { x: last, y: first };
    }

    // Strip off the :line:char suffix.
    let path = &bytes[..len];
    let path = unsafe { OsStr::from_encoded_bytes_unchecked(path) };
    let path = Path::new(path);
    (path, Some(goto))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::{SystemTime, UNIX_EPOCH};

    #[test]
    fn test_parse_last_numbers() {
        fn parse(s: &str) -> (&str, Option<Point>) {
            let (p, g) = parse_filename_goto(Path::new(s));
            (p.to_str().unwrap(), g)
        }

        assert_eq!(parse("123"), ("123", None));
        assert_eq!(parse("abc"), ("abc", None));
        assert_eq!(parse(":123"), (":123", None));
        assert_eq!(parse("abc:123"), ("abc", Some(Point { x: 1, y: 123 })));
        assert_eq!(parse("45:123"), ("45", Some(Point { x: 1, y: 123 })));
        assert_eq!(parse(":45:123"), (":45", Some(Point { x: 1, y: 123 })));
        assert_eq!(parse("abc:45:123"), ("abc", Some(Point { x: 123, y: 45 })));
        assert_eq!(parse("abc:def:123"), ("abc:def", Some(Point { x: 1, y: 123 })));
        assert_eq!(parse("1:2:3"), ("1", Some(Point { x: 3, y: 2 })));
        assert_eq!(parse("::3"), (":", Some(Point { x: 1, y: 3 })));
        assert_eq!(parse("1::3"), ("1:", Some(Point { x: 1, y: 3 })));
        assert_eq!(parse(""), ("", None));
        assert_eq!(parse(":"), (":", None));
        assert_eq!(parse("::"), ("::", None));
        assert_eq!(parse("a:1"), ("a", Some(Point { x: 1, y: 1 })));
        assert_eq!(parse("1:a"), ("1:a", None));
        assert_eq!(parse("file.txt:10"), ("file.txt", Some(Point { x: 1, y: 10 })));
        assert_eq!(parse("file.txt:10:5"), ("file.txt", Some(Point { x: 5, y: 10 })));
        assert_eq!(parse("file.txt:-1"), ("file.txt", Some(Point { x: 1, y: -1 })));
        assert_eq!(parse("file.txt:-10:5"), ("file.txt", Some(Point { x: 5, y: -10 })));
        assert_eq!(parse("file.txt:10:-5"), ("file.txt:10", Some(Point { x: 1, y: -5 })));
        assert_eq!(parse("file.txt:-"), ("file.txt:-", None));
    }

    #[test]
    fn test_initial_settings_propagate_to_documents() {
        let settings = InitialDocumentSettings {
            line_terminator_crlf: Some(true),
            output_encoding: Some("UTF-8 BOM"),
            indent_with_tabs: Some(true),
            tab_width: Some(3),
        };
        let mut manager = DocumentManager::default();
        manager.set_initial_settings(settings);

        let nonce = SystemTime::now().duration_since(UNIX_EPOCH).unwrap().as_nanos();
        for index in 0..2 {
            let path = std::env::temp_dir().join(format!("edit-cli-{nonce}-{index}.txt"));
            manager.add_file_path(&path).unwrap();
        }
        manager.add_untitled().unwrap();

        assert_eq!(manager.list.len(), 3);
        for doc in &manager.list {
            let tb = doc.buffer.borrow();
            assert!(tb.is_crlf());
            assert_eq!(tb.encoding(), "UTF-8 BOM");
            assert!(tb.indent_with_tabs());
            assert_eq!(tb.tab_size(), 3);
            assert!(!tb.is_dirty());
        }
    }

    #[test]
    fn test_initial_output_encoding_does_not_rewrite_open_file() {
        let nonce = SystemTime::now().duration_since(UNIX_EPOCH).unwrap().as_nanos();
        let path = std::env::temp_dir().join(format!("edit-cli-existing-{nonce}.txt"));
        std::fs::write(&path, b"existing\n").unwrap();

        let mut manager = DocumentManager::default();
        manager.set_initial_settings(InitialDocumentSettings {
            output_encoding: Some("UTF-8 BOM"),
            ..Default::default()
        });
        let doc = manager.add_file_path(&path).unwrap();

        assert_eq!(doc.buffer.borrow().encoding(), "UTF-8 BOM");
        assert!(doc.buffer.borrow().is_dirty());
        assert_eq!(std::fs::read(&path).unwrap(), b"existing\n");

        std::fs::remove_file(path).unwrap();
    }

    #[test]
    fn test_matching_output_preferences_do_not_dirty_existing_file() {
        let nonce = SystemTime::now().duration_since(UNIX_EPOCH).unwrap().as_nanos();
        let path = std::env::temp_dir().join(format!("edit-cli-unchanged-{nonce}.txt"));
        std::fs::write(&path, b"existing\n").unwrap();

        let mut manager = DocumentManager::default();
        manager.set_initial_settings(InitialDocumentSettings {
            line_terminator_crlf: Some(false),
            output_encoding: Some("UTF-8"),
            ..Default::default()
        });
        let doc = manager.add_file_path(&path).unwrap();

        assert!(!doc.buffer.borrow().is_dirty());
        std::fs::remove_file(path).unwrap();
    }

    #[test]
    fn test_save_applies_initial_newline_and_encoding_preferences() {
        let nonce = SystemTime::now().duration_since(UNIX_EPOCH).unwrap().as_nanos();
        let path = std::env::temp_dir().join(format!("edit-cli-save-format-{nonce}.txt"));
        std::fs::write(&path, b"first\nsecond\n").unwrap();

        let mut manager = DocumentManager::default();
        manager.set_initial_settings(InitialDocumentSettings {
            line_terminator_crlf: Some(true),
            output_encoding: Some("UTF-8 BOM"),
            ..Default::default()
        });
        let doc = manager.add_file_path(&path).unwrap();
        assert!(doc.buffer.borrow().is_dirty());

        doc.save(None).unwrap();
        assert_eq!(std::fs::read(&path).unwrap(), b"\xEF\xBB\xBFfirst\r\nsecond\r\n");
        assert!(!doc.buffer.borrow().is_dirty());
        std::fs::remove_file(path).unwrap();
    }
}
