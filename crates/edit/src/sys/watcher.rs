// Copyright (c) Microsoft Corporation.
// Licensed under the MIT License.

//! Native file change notifications.
//!
//! Notifications are only hints: They may be spurious, coalesced, or missing entirely
//! (e.g. inotify doesn't report changes made by other NFS clients). The caller must
//! compare the files itself and should also do so at opportune times (e.g. when activated).

use std::path::{Path, PathBuf};

#[cfg(unix)]
use super::unix::Watches;
#[cfg(windows)]
use super::windows::Watches;

/// Watches a set of files. Pass it to [`super::read_stdin`] to get woken up on changes.
#[derive(Default)]
pub struct FileWatcher {
    paths: Vec<PathBuf>,
    watches: Option<Watches>,
    /// Some files couldn't be watched.
    incomplete: bool,
    /// The number of [`Self::paths`] whose directory existed when we created the watches.
    existing_dirs: usize,
    changed: bool,
}

impl FileWatcher {
    /// Watches exactly the given files, which don't need to exist.
    ///
    /// Returns `true` if the watches were recreated. Changes made in the meantime
    /// may have been missed in that case, so the caller should check the files.
    pub fn sync<'a>(&mut self, paths: impl Iterator<Item = &'a Path> + Clone) -> bool {
        let stale = self.watches.as_ref().is_some_and(|w| w.stale);
        // If a directory got created since (e.g. by saving a new file), we can watch it now.
        let retry = self.incomplete && self.count_existing_dirs() != self.existing_dirs;
        if !stale
            && !retry
            && paths.clone().count() == self.paths.len()
            && paths.clone().all(|path| self.paths.iter().any(|p| p == path))
        {
            return false;
        }

        self.paths = paths.map(Path::to_path_buf).collect();
        self.watches = None; // Release the old watches first.
        self.incomplete = false;
        self.existing_dirs = self.count_existing_dirs();

        if !self.paths.is_empty() {
            // If a path is a symlink, both the link and its target may change.
            let mut targets = self.paths.clone();
            for path in &self.paths {
                if let Ok(path) = super::canonicalize(path)
                    && !targets.contains(&path)
                {
                    targets.push(path);
                }
            }

            self.watches = Watches::new(&targets);
            self.incomplete = self.watches.as_ref().is_none_or(|w| w.incomplete);
        }

        true
    }

    fn count_existing_dirs(&self) -> usize {
        self.paths.iter().filter(|p| parent_dir(p).is_dir()).count()
    }

    /// Returns whether there was a notification since the last call.
    pub fn take_changed(&mut self) -> bool {
        std::mem::take(&mut self.changed)
    }

    #[cfg(unix)]
    pub(super) fn poll_fd(&self) -> std::ffi::c_int {
        // poll() ignores negative file descriptors.
        self.watches.as_ref().map_or(-1, |w| w.poll_fd())
    }

    /// Call this when [`Self::poll_fd`] is ready. Returns `true` if a watched file may have changed.
    #[cfg(unix)]
    pub(super) fn on_ready(&mut self) -> bool {
        let changed = self.watches.as_mut().is_some_and(|w| w.drain());
        self.changed |= changed;
        changed
    }

    #[cfg(windows)]
    pub(super) fn handles(&self) -> &[windows_sys::Win32::Foundation::HANDLE] {
        self.watches.as_ref().map_or(&[], |w| w.handles())
    }

    /// Call this when the given index in [`Self::handles`] got signaled.
    #[cfg(windows)]
    pub(super) fn on_signaled(&mut self, index: usize) {
        if let Some(w) = &mut self.watches {
            w.rearm(index);
        }
        self.changed = true;
    }
}

/// Returns the directory containing the given file.
pub(super) fn parent_dir(path: &Path) -> &Path {
    match path.parent() {
        Some(dir) if !dir.as_os_str().is_empty() => dir,
        _ => Path::new("."),
    }
}

#[cfg(all(
    test,
    any(
        windows,
        target_os = "linux",
        target_os = "android",
        target_vendor = "apple",
        target_os = "freebsd",
        target_os = "netbsd",
        target_os = "openbsd",
        target_os = "dragonfly",
    )
))]
mod tests {
    use std::fs;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::time::{Duration, Instant};

    use super::*;

    struct TestDir(PathBuf);

    impl TestDir {
        fn new() -> Self {
            static NEXT: AtomicUsize = AtomicUsize::new(0);
            let id = NEXT.fetch_add(1, Ordering::Relaxed);
            let path =
                std::env::temp_dir().join(format!("edit-watcher-{}-{id}", std::process::id()));
            fs::create_dir(&path).unwrap();
            Self(path)
        }
    }

    impl Drop for TestDir {
        fn drop(&mut self) {
            _ = fs::remove_dir_all(&self.0);
        }
    }

    /// Does the same as `read_stdin`, but without the stdin.
    fn wait(watcher: &mut FileWatcher, timeout: Duration) -> bool {
        let deadline = Instant::now() + timeout;
        while !watcher.take_changed() {
            let ms = deadline.saturating_duration_since(Instant::now()).as_millis();
            if ms == 0 {
                return false;
            }

            #[cfg(unix)]
            {
                let mut fd =
                    libc::pollfd { fd: watcher.poll_fd(), events: libc::POLLIN, revents: 0 };
                if unsafe { libc::poll(&mut fd, 1, ms as i32) } > 0 {
                    watcher.on_ready();
                }
            }
            #[cfg(windows)]
            {
                use windows_sys::Win32::System::Threading::WaitForMultipleObjects;
                let handles = watcher.handles();
                let len = handles.len();
                let ret = unsafe {
                    WaitForMultipleObjects(len as u32, handles.as_ptr(), 0, ms as u32) as usize
                };
                if ret < len {
                    watcher.on_signaled(ret);
                }
            }
        }
        true
    }

    fn sync(watcher: &mut FileWatcher, path: &Path) -> bool {
        watcher.sync([path].into_iter())
    }

    /// Discards trailing notifications of previous changes.
    fn settle(watcher: &mut FileWatcher, path: &Path) {
        while wait(watcher, Duration::from_millis(200)) {
            sync(watcher, path);
        }
    }

    const TIMEOUT: Duration = Duration::from_secs(5);

    #[test]
    fn reports_writes_replacements_and_creation() {
        let dir = TestDir::new();
        let path = dir.0.join("file.txt");
        let temp = dir.0.join("file.tmp");
        let mut watcher = FileWatcher::default();

        // The file doesn't exist yet.
        assert!(sync(&mut watcher, &path));
        assert!(!watcher.incomplete);
        assert!(!wait(&mut watcher, Duration::from_millis(100)));
        fs::write(&path, "created").unwrap();
        assert!(wait(&mut watcher, TIMEOUT));
        settle(&mut watcher, &path);

        fs::write(&path, "written in-place").unwrap();
        assert!(wait(&mut watcher, TIMEOUT));
        settle(&mut watcher, &path);

        // Watches must survive replacements, so do it twice.
        for contents in ["replaced", "replaced again"] {
            fs::write(&temp, contents).unwrap();
            settle(&mut watcher, &path);
            fs::rename(&temp, &path).unwrap();
            assert!(wait(&mut watcher, TIMEOUT));
            settle(&mut watcher, &path);
        }
    }

    #[test]
    fn reading_does_not_notify() {
        let dir = TestDir::new();
        let path = dir.0.join("file.txt");
        fs::write(&path, "text").unwrap();
        let mut watcher = FileWatcher::default();
        sync(&mut watcher, &path);
        settle(&mut watcher, &path);

        // Otherwise, checking a file would trigger another check.
        fs::read(&path).unwrap();
        assert!(!wait(&mut watcher, Duration::from_millis(200)));
    }

    #[test]
    fn sync_only_recreates_watches_if_needed() {
        let dir = TestDir::new();
        let (a, b) = (dir.0.join("a"), dir.0.join("b"));
        let mut watcher = FileWatcher::default();

        assert!(!watcher.sync(std::iter::empty()));
        assert!(watcher.sync([&*a, &*b].into_iter()));
        // Switching between documents changes their order.
        assert!(!watcher.sync([&*b, &*a].into_iter()));
        assert!(watcher.sync([&*a].into_iter()));

        // Directories may get created later on.
        let path = dir.0.join("missing").join("file");
        assert!(sync(&mut watcher, &path));
        assert!(watcher.incomplete);
        assert!(!sync(&mut watcher, &path));
        fs::create_dir(path.parent().unwrap()).unwrap();
        assert!(sync(&mut watcher, &path));
        assert!(!watcher.incomplete);
        fs::write(&path, "text").unwrap();
        assert!(wait(&mut watcher, TIMEOUT));
    }

    #[test]
    fn watched_directory_can_be_deleted() {
        let dir = TestDir::new();
        let sub = dir.0.join("sub");
        let path = sub.join("file.txt");
        fs::create_dir(&sub).unwrap();
        fs::write(&path, "text").unwrap();
        let mut watcher = FileWatcher::default();
        sync(&mut watcher, &path);

        fs::remove_dir_all(&sub).unwrap();
        assert!(wait(&mut watcher, TIMEOUT));
    }

    #[cfg(unix)]
    #[test]
    fn reports_changes_to_symlink_targets() {
        let (dir, target_dir) = (TestDir::new(), TestDir::new());
        let (link, target) = (dir.0.join("link"), target_dir.0.join("target"));
        fs::write(&target, "text").unwrap();
        std::os::unix::fs::symlink(&target, &link).unwrap();
        let mut watcher = FileWatcher::default();
        sync(&mut watcher, &link);

        fs::write(&target, "changed").unwrap();
        assert!(wait(&mut watcher, TIMEOUT));
    }
}
