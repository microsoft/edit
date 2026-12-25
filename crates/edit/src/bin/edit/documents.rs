// Copyright (c) Microsoft Corporation.
// Licensed under the MIT License.

use std::ffi::OsStr;
use std::fs::File;
use std::path::{Path, PathBuf};
use std::time::SystemTime;
use std::{fs, io};

use edit::buffer::TextBuffer;
use edit::helpers::{CoordType, Point};
use edit::lsh::{FILE_ASSOCIATIONS, Language, process_file_associations};
use edit::tui::{RcTextBufferView, TextBufferView};
use edit::{path, sys};

use crate::apperr;
use crate::settings::Settings;
use crate::state::DisplayablePathBuf;

#[derive(PartialEq, Eq)]
struct FileVersion {
    id: sys::FileId,
    len: u64,
    modified: Option<SystemTime>,
}

/// Returns the version of the given file by handle or path.
///
/// Returns `None` for anything but regular files, as there's no point in watching those.
/// In particular, opening a FIFO just to check it would block until there's a writer.
fn file_version(file: Option<&File>, path: &Path) -> io::Result<Option<FileVersion>> {
    let metadata = match file {
        Some(file) => file.metadata()?,
        None => fs::metadata(path)?,
    };
    if !metadata.is_file() {
        return Ok(None);
    }
    Ok(Some(FileVersion {
        id: sys::file_id(file, path)?,
        len: metadata.len(),
        modified: metadata.modified().ok(),
    }))
}

/// Same as [`file_version`], but also returns `None` if the file doesn't exist.
fn version_at_path(path: &Path) -> io::Result<Option<FileVersion>> {
    match file_version(None, path) {
        Err(err) if err.kind() == io::ErrorKind::NotFound => Ok(None),
        res => res,
    }
}

#[derive(PartialEq, Eq, Debug)]
pub enum DiskChange {
    None,
    Reloaded,
    Conflict,
}

pub struct Document {
    pub view: RcTextBufferView,
    pub path: Option<PathBuf>,
    pub dir: Option<DisplayablePathBuf>,
    pub filename: String,
    pub file_id: Option<sys::FileId>,
    disk_version: Option<FileVersion>,
    /// The encoding of the file on disk, as opposed to the one it'll be saved with.
    disk_encoding: &'static str,
    /// The encoding explicitly chosen by the user, if any. Reloading must not guess it anew.
    encoding_override: Option<&'static str>,
    conflict_reported: bool,
    pending_version: Option<FileVersion>,
    /// The number of consecutive checks that failed, e.g. because another process locked the file.
    failed_checks: u32,
    pub new_file_counter: usize,
    pub language_override: Option<Option<&'static Language>>,
}

impl Document {
    /// How often to retry failed checks before reporting the error.
    const MAX_FAILED_CHECKS: u32 = 20;

    pub fn disk_differs(&self) -> io::Result<bool> {
        let Some(path) = self.path.as_deref() else { return Ok(false) };
        Ok(version_at_path(path)? != self.disk_version)
    }

    pub fn check_for_changes(&mut self) -> apperr::Result<DiskChange> {
        let Some(path) = self.path.as_deref() else { return Ok(DiskChange::None) };
        let version = match version_at_path(path) {
            Ok(version) => version,
            Err(err) => return self.check_failed(err.into()),
        };
        if version == self.disk_version {
            self.reset_disk_checks();
            return Ok(DiskChange::None);
        }
        if self.view.buffer.borrow().is_dirty() {
            self.pending_version = None;
            self.failed_checks = 0;
            if !self.conflict_reported {
                self.conflict_reported = true;
                return Ok(DiskChange::Conflict);
            }
            return Ok(DiskChange::None);
        }
        // A missing file may be in the middle of an atomic replacement. Retry later.
        if version.is_none() {
            self.pending_version = None;
            self.failed_checks = 0;
            return Ok(DiskChange::None);
        }
        // Wait for the same version on two checks, so an in-place formatter's
        // truncate/write sequence is less likely to be mistaken for a complete file.
        if self.pending_version != version {
            self.pending_version = version;
            self.failed_checks = 0;
            return Ok(DiskChange::None);
        }
        match self.reread(None) {
            Ok(()) => Ok(DiskChange::Reloaded),
            Err(err) => self.check_failed(err),
        }
    }

    /// Failures are often transient, so only report them if they persist, and only once.
    fn check_failed(&mut self, err: apperr::Error) -> apperr::Result<DiskChange> {
        self.failed_checks = self.failed_checks.saturating_add(1);
        if self.failed_checks == Self::MAX_FAILED_CHECKS { Err(err) } else { Ok(DiskChange::None) }
    }

    /// Whether [`Self::check_for_changes`] should be called again, without waiting for a notification.
    fn needs_recheck(&self) -> bool {
        self.failed_checks < Self::MAX_FAILED_CHECKS
            && (self.failed_checks != 0 || self.pending_version.is_some())
    }

    fn reset_disk_checks(&mut self) {
        self.conflict_reported = false;
        self.pending_version = None;
        self.failed_checks = 0;
    }

    pub fn save(&mut self, new_path: Option<PathBuf>) -> apperr::Result<()> {
        self.save_inner(new_path, false)
    }

    pub fn save_overwriting(&mut self) -> apperr::Result<()> {
        self.save_inner(None, true)
    }

    fn save_inner(&mut self, new_path: Option<PathBuf>, overwrite: bool) -> apperr::Result<()> {
        let path = new_path.as_deref().unwrap_or_else(|| self.path.as_ref().unwrap().as_path());
        if new_path.is_none() && !overwrite && self.disk_differs()? {
            return Err(io::Error::new(io::ErrorKind::AlreadyExists, "file changed on disk").into());
        }
        let mut file = DocumentManager::open_for_writing(path)?;
        self.view.buffer.borrow_mut().write_file(&mut file)?;
        self.disk_version = file_version(Some(&file), path)?;
        self.file_id = Some(sys::file_id(Some(&file), path)?);
        self.reset_disk_checks();

        // The user converted the file to another encoding.
        let encoding = self.view.buffer.borrow().encoding();
        if self.disk_encoding != encoding {
            self.disk_encoding = encoding;
            self.encoding_override = Some(encoding);
        }

        if let Some(path) = new_path {
            self.set_path(path);
        }
        Ok(())
    }

    /// Reads the file from disk again. If no `encoding` is given, it uses the one the user
    /// chose previously, and otherwise detects it.
    pub fn reread(&mut self, encoding: Option<&'static str>) -> apperr::Result<()> {
        let path = self.path.as_ref().unwrap().as_path();
        let mut file = DocumentManager::open_for_reading(path)?;
        let version = file_version(Some(&file), path)?;
        let encoding = encoding.or(self.encoding_override);
        self.view.buffer.borrow_mut().reload_file(&mut file, encoding, || {
            if version_at_path(path)? == version {
                Ok(())
            } else {
                Err(io::Error::other("file changed while reading").into())
            }
        })?;
        self.file_id = Some(sys::file_id(Some(&file), path)?);
        self.disk_version = version;
        self.disk_encoding = self.view.buffer.borrow().encoding();
        self.encoding_override = encoding;
        self.reset_disk_checks();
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
                return lang;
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
}

impl DocumentManager {
    #[inline]
    pub fn len(&self) -> usize {
        self.list.len()
    }

    pub fn paths(&self) -> impl Iterator<Item = &Path> + Clone {
        self.list.iter().filter_map(|doc| doc.path.as_deref())
    }

    /// Returns `true` if a changed file will be reloaded once it's stable and readable,
    /// which requires another call to [`Self::check_for_changes`].
    pub fn has_pending_reloads(&self) -> bool {
        self.list.iter().any(|doc| doc.needs_recheck())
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
        let view = Self::create_view()?;
        let disk_encoding = view.buffer.borrow().encoding();
        let mut doc = Document {
            view,
            path: None,
            dir: Default::default(),
            filename: Default::default(),
            file_id: None,
            disk_version: None,
            disk_encoding,
            encoding_override: None,
            conflict_reported: false,
            pending_version: None,
            failed_checks: 0,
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

        let disk_version = match &file {
            Some(file) => file_version(Some(file), &path)?,
            None => None,
        };
        let file_id = file.as_ref().map(|file| sys::file_id(Some(file), &path)).transpose()?;

        // Check if the file is already open.
        if file_id.is_some() && self.update_active(|doc| doc.file_id == file_id) {
            let doc = self.active_mut().unwrap();
            return Ok(doc);
        }

        let view = Self::create_view()?;
        if let Some(file) = &mut file {
            view.buffer.borrow_mut().read_file(file, None)?;
        }
        let disk_encoding = view.buffer.borrow().encoding();

        let mut doc = Document {
            view,
            path: None,
            dir: None,
            filename: Default::default(),
            file_id,
            disk_version,
            disk_encoding,
            encoding_override: None,
            conflict_reported: false,
            pending_version: None,
            failed_checks: 0,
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

    /// Reopens the document named by a pending external-change warning, if still open.
    pub fn reopen_path(&mut self, path: &Path) -> apperr::Result<()> {
        if let Some(doc) = self.list.iter_mut().find(|doc| doc.path.as_deref() == Some(path)) {
            doc.reread(None)?;
        }
        Ok(())
    }

    pub fn check_for_changes(&mut self) -> Vec<(PathBuf, apperr::Result<DiskChange>)> {
        self.list
            .iter_mut()
            .filter_map(|doc| {
                let result = doc.check_for_changes();
                if matches!(result, Ok(DiskChange::None)) {
                    None
                } else {
                    Some((doc.path.clone()?, result))
                }
            })
            .collect()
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

    fn create_view() -> apperr::Result<RcTextBufferView> {
        let buffer = TextBuffer::new_rc(false)?;
        {
            let settings = Settings::borrow();
            let mut tb = buffer.borrow_mut();
            tb.set_auto_indent(settings.auto_indent);
            tb.set_trim_auto_whitespace(settings.trim_auto_whitespace);
            tb.set_insert_final_newline(!cfg!(windows)); // As mandated by POSIX.
            tb.set_margin_enabled(true);
            tb.set_line_highlight_enabled(true);
        }
        let view = TextBufferView::new_rc(buffer);
        view.set_scroll_beyond_last_line(Settings::borrow().scroll_beyond_last_line);
        Ok(view)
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
    use std::sync::atomic::{AtomicUsize, Ordering};

    use super::*;

    static NEXT_FILE: AtomicUsize = AtomicUsize::new(0);

    struct TestFile(PathBuf);

    impl TestFile {
        fn new(contents: &str) -> Self {
            let path = std::env::temp_dir().join(format!(
                "edit-219-{}-{}",
                std::process::id(),
                NEXT_FILE.fetch_add(1, Ordering::Relaxed)
            ));
            fs::write(&path, contents).unwrap();
            Self(path)
        }
    }

    impl Drop for TestFile {
        fn drop(&mut self) {
            let _ = fs::remove_file(&self.0);
        }
    }

    #[test]
    fn reload_clean_file_and_keep_dirty_file() {
        let file = TestFile::new("before");
        let mut manager = DocumentManager::default();
        manager.add_file_path(&file.0).unwrap();
        assert_eq!(manager.active_mut().unwrap().check_for_changes().unwrap(), DiskChange::None);

        fs::write(&file.0, "after external formatting").unwrap();
        let doc = manager.active_mut().unwrap();
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::None);
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::Reloaded);
        assert_eq!(doc.view.buffer.borrow().read_forward(0), b"after external formatting");
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::None);

        doc.view.buffer.borrow_mut().mark_as_dirty();
        fs::write(&file.0, "external edit").unwrap();
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::Conflict);
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::None);
        assert_eq!(doc.view.buffer.borrow().read_forward(0), b"after external formatting");
        assert!(doc.save(None).is_err());
        assert_eq!(fs::read(&file.0).unwrap(), b"external edit");
        manager.reopen_path(&file.0).unwrap();
        assert_eq!(
            manager.active().unwrap().view.buffer.borrow().read_forward(0),
            b"external edit"
        );
        assert!(!manager.active().unwrap().view.buffer.borrow().is_dirty());
        let doc = manager.active_mut().unwrap();
        fs::write(&file.0, "another external edit").unwrap();
        assert!(doc.save(None).is_err());
        doc.save_overwriting().unwrap();
        assert_eq!(fs::read(&file.0).unwrap(), b"external edit");
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::None);
    }

    #[test]
    fn atomic_replace_and_self_save() {
        let file = TestFile::new("old");
        let replacement = TestFile::new("new text");
        let mut manager = DocumentManager::default();
        manager.add_file_path(&file.0).unwrap();

        fs::remove_file(&file.0).unwrap();
        assert_eq!(manager.active_mut().unwrap().check_for_changes().unwrap(), DiskChange::None);
        fs::rename(&replacement.0, &file.0).unwrap();
        let doc = manager.active_mut().unwrap();
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::None);
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::Reloaded);
        doc.save(None).unwrap();
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::None);
    }

    #[test]
    fn checks_inactive_files_but_ignores_untitled() {
        let file1 = TestFile::new("first");
        let file2 = TestFile::new("second");
        let mut manager = DocumentManager::default();
        manager.add_file_path(&file1.0).unwrap();
        manager.add_file_path(&file2.0).unwrap();
        manager.add_untitled().unwrap();
        fs::write(&file1.0, "first changed and longer").unwrap();
        assert!(!manager.has_pending_reloads());
        assert!(manager.check_for_changes().is_empty());
        assert!(manager.has_pending_reloads());
        let results = manager.check_for_changes();
        assert!(!manager.has_pending_reloads());
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].0, file1.0);
        assert_eq!(results[0].1.as_ref().unwrap(), &DiskChange::Reloaded);
    }

    #[test]
    fn keeping_changes_does_not_reload_and_save_stays_guarded() {
        let file = TestFile::new("saved text");
        let mut manager = DocumentManager::default();
        let doc = manager.add_file_path(&file.0).unwrap();
        doc.view.buffer.borrow_mut().mark_as_dirty();
        fs::write(&file.0, "external edit").unwrap();

        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::Conflict);
        // "Keep Changes" dismisses the warning without reopening the document.
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::None);
        assert_eq!(doc.view.buffer.borrow().read_forward(0), b"saved text");
        assert!(doc.view.buffer.borrow().is_dirty());
        assert!(doc.save(None).is_err());
        assert_eq!(fs::read(&file.0).unwrap(), b"external edit");
    }

    #[test]
    fn reloads_after_kept_changes_were_undone() {
        let file = TestFile::new("saved text");
        let mut manager = DocumentManager::default();
        let doc = manager.add_file_path(&file.0).unwrap();
        doc.view.buffer.borrow_mut().mark_as_dirty();
        fs::write(&file.0, "external edit").unwrap();
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::Conflict);
        assert!(!manager.has_pending_reloads());

        manager.active_mut().unwrap().view.buffer.borrow_mut().mark_as_clean();
        assert!(manager.check_for_changes().is_empty());
        assert!(manager.has_pending_reloads());
        assert_eq!(manager.check_for_changes()[0].1.as_ref().unwrap(), &DiskChange::Reloaded);
        assert!(!manager.has_pending_reloads());
    }

    #[test]
    fn failed_reopen_preserves_dirty_contents() {
        let file = TestFile::new("unsaved text");
        let mut manager = DocumentManager::default();
        let doc = manager.add_file_path(&file.0).unwrap();
        doc.view.buffer.borrow_mut().mark_as_dirty();
        fs::remove_file(&file.0).unwrap();

        // "Reopen" cannot discard edits if the file is temporarily missing.
        assert!(manager.reopen_path(&file.0).is_err());
        let doc = manager.active().unwrap();
        assert!(doc.view.buffer.borrow().is_dirty());
        assert_eq!(doc.view.buffer.borrow().read_forward(0), b"unsaved text");
    }

    #[test]
    fn newly_created_file_reloads_clean_missing_document() {
        let file = TestFile::new("placeholder");
        fs::remove_file(&file.0).unwrap();
        let mut manager = DocumentManager::default();
        let doc = manager.add_file_path(&file.0).unwrap();
        fs::write(&file.0, "new file").unwrap();

        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::None);
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::Reloaded);
        assert_eq!(doc.view.buffer.borrow().read_forward(0), b"new file");
    }

    #[test]
    fn failed_reload_preserves_contents_and_cursor() {
        let file = TestFile::new("first line\nsecond line");
        let mut manager = DocumentManager::default();
        let doc = manager.add_file_path(&file.0).unwrap();
        doc.view.buffer.borrow_mut().cursor_move_to_logical(Point { x: 3, y: 1 });
        let cursor = doc.view.buffer.borrow().cursor_logical_pos();
        let mut open = File::open(&file.0).unwrap();
        assert!(
            doc.view
                .buffer
                .borrow_mut()
                .reload_file(&mut open, None, || {
                    Err(io::Error::other("interrupted read").into())
                })
                .is_err()
        );
        assert_eq!(doc.view.buffer.borrow().read_forward(0), b"first line\nsecond line");
        assert_eq!(doc.view.buffer.borrow().cursor_logical_pos(), cursor);
    }

    /// Runs checks until a changed file got reloaded.
    fn reload(doc: &mut Document) {
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::None);
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::Reloaded);
    }

    // Uses "UTF-8 BOM" as the explicitly chosen encoding, because it doesn't depend on ICU.
    #[test]
    fn reloading_keeps_chosen_encoding() {
        let file = TestFile::new("one");
        let mut manager = DocumentManager::default();
        let doc = manager.add_file_path(&file.0).unwrap();

        // Detected encodings aren't sticky...
        fs::write(&file.0, "\u{feff}with BOM").unwrap();
        reload(doc);
        assert_eq!(doc.view.buffer.borrow().encoding(), "UTF-8 BOM");
        fs::write(&file.0, "without").unwrap();
        reload(doc);
        assert_eq!(doc.view.buffer.borrow().encoding(), "UTF-8");

        // ...and neither are unsaved conversions, ...
        doc.view.buffer.borrow_mut().set_encoding("UTF-8 BOM");
        doc.reread(None).unwrap();
        assert_eq!(doc.view.buffer.borrow().encoding(), "UTF-8");

        // ...but saved conversions are, ...
        doc.view.buffer.borrow_mut().set_encoding("UTF-8 BOM");
        doc.save(None).unwrap();
        fs::write(&file.0, "external edit").unwrap();
        reload(doc);
        assert_eq!(doc.view.buffer.borrow().encoding(), "UTF-8 BOM");

        // ...as is reopening the file with a specific encoding.
        doc.reread(Some("UTF-8")).unwrap();
        fs::write(&file.0, "another external edit").unwrap();
        reload(doc);
        assert_eq!(doc.view.buffer.borrow().encoding(), "UTF-8");
    }

    #[test]
    fn reloading_keeps_chosen_indentation() {
        let file = TestFile::new("a\n  b\n");
        let mut manager = DocumentManager::default();
        let doc = manager.add_file_path(&file.0).unwrap();
        assert_eq!(doc.view.buffer.borrow().tab_size(), 2);

        // Follow external reformatting...
        fs::write(&file.0, "a\n    b\n").unwrap();
        reload(doc);
        assert_eq!(doc.view.buffer.borrow().tab_size(), 4);

        // ...unless the user chose something else.
        doc.view.buffer.borrow_mut().set_tab_size(8);
        doc.view.buffer.borrow_mut().set_indent_with_tabs(true);
        fs::write(&file.0, "a\n  b\n  c\n").unwrap();
        reload(doc);
        assert_eq!(doc.view.buffer.borrow().tab_size(), 8);
        assert!(doc.view.buffer.borrow().indent_with_tabs());
    }

    #[test]
    fn persistent_failures_are_reported_once() {
        let file = TestFile::new("text");
        let mut manager = DocumentManager::default();
        let doc = manager.add_file_path(&file.0).unwrap();
        let fail = |doc: &mut Document| doc.check_failed(io::Error::other("locked").into());

        for _ in 1..Document::MAX_FAILED_CHECKS {
            assert_eq!(fail(doc).unwrap(), DiskChange::None);
            assert!(doc.needs_recheck());
        }
        assert!(fail(doc).is_err());
        assert!(!doc.needs_recheck());
        assert_eq!(fail(doc).unwrap(), DiskChange::None);
        assert!(!doc.needs_recheck());

        // Failures must not hide a later conflict.
        doc.view.buffer.borrow_mut().mark_as_dirty();
        fs::write(&file.0, "external edit").unwrap();
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::Conflict);
        assert!(!doc.needs_recheck());
    }

    #[cfg(windows)]
    #[test]
    fn retries_locked_files() {
        use std::os::windows::fs::OpenOptionsExt as _;

        let file = TestFile::new("text");
        let mut manager = DocumentManager::default();
        let doc = manager.add_file_path(&file.0).unwrap();
        fs::write(&file.0, "external edit").unwrap();

        let lock = fs::OpenOptions::new().read(true).share_mode(0).open(&file.0).unwrap();
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::None);
        assert!(doc.needs_recheck());
        drop(lock);
        reload(doc);
        assert!(!doc.needs_recheck());
    }

    #[cfg(unix)]
    #[test]
    fn checking_a_fifo_does_not_block() {
        use std::os::unix::ffi::OsStrExt as _;

        let file = TestFile::new("");
        fs::remove_file(&file.0).unwrap();
        let path = std::ffi::CString::new(file.0.as_os_str().as_bytes()).unwrap();
        assert_eq!(unsafe { libc::mkfifo(path.as_ptr(), 0o600) }, 0);

        let writer = std::thread::spawn({
            let path = file.0.clone();
            move || fs::write(path, "piped").unwrap()
        });
        let mut manager = DocumentManager::default();
        let doc = manager.add_file_path(&file.0).unwrap();
        writer.join().unwrap();

        // Without a writer, opening the FIFO again would block forever.
        assert_eq!(doc.check_for_changes().unwrap(), DiskChange::None);
        assert!(!doc.needs_recheck());
        assert!(!doc.disk_differs().unwrap());
        assert_eq!(doc.view.buffer.borrow().read_forward(0), b"piped");
    }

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
}
