use std::path::{Path, PathBuf};

use edit::arena::{arena_format, read_to_string, scratch_arena};
use edit::buffer::TextBuffer;
use edit::cell::{Ref, SemiRefCell};
use edit::json;
use edit::lsh::{LANGUAGES, Language};

use crate::apperr;
use crate::state::DisplayablePathBuf;

const RECENT_FILES_NAME: &str = "recent.txt";
const RECENT_FILES_MAX: usize = 5;

pub struct Settings {
    pub path: PathBuf,
    pub file_associations: Vec<(String, &'static Language)>,
    /// Most recently opened files, newest first. Stored separately from settings.json,
    /// because that file is owned by the user and we must not rewrite it.
    pub recent_files: Vec<DisplayablePathBuf>,
}

struct SettingsCell(SemiRefCell<Settings>);
unsafe impl Sync for SettingsCell {}
static SETTINGS: SettingsCell = SettingsCell(SemiRefCell::new(Settings::new()));

impl Settings {
    /// Fills the given settings.json text buffer with some initial contents for convenience.
    pub fn bootstrap(tb: &mut TextBuffer) {
        tb.set_crlf(false);
        tb.write_raw(b"{\n}\n");
        tb.cursor_move_to_logical(Default::default());
        tb.mark_as_clean();
    }

    const fn new() -> Self {
        Settings { path: PathBuf::new(), file_associations: Vec::new(), recent_files: Vec::new() }
    }

    pub fn borrow() -> Ref<'static, Settings> {
        SETTINGS.0.borrow()
    }

    pub fn reload() -> apperr::Result<()> {
        let s = &mut *SETTINGS.0.borrow_mut();

        // Reset all members if we had been loaded previously.
        if !s.path.as_os_str().is_empty() {
            *s = Settings::new();
        }

        s.load()
    }

    fn load(&mut self) -> apperr::Result<()> {
        self.path = match settings_json_path() {
            Some(p) => p,
            None => return Ok(()),
        };

        self.load_recent_files();

        let scratch = scratch_arena(None);
        let str = match read_to_string(&scratch, &self.path) {
            Err(err) if err.kind() == std::io::ErrorKind::NotFound => return Ok(()),
            Err(err) => return Err(err.into()),
            Ok(str) => str,
        };
        let Ok(json) = json::parse(&scratch, &str) else {
            return Err(apperr::Error::SettingsInvalid("Invalid JSON"));
        };
        let Some(root) = json.as_object() else {
            return Err(apperr::Error::SettingsInvalid("Non-object root"));
        };

        if let Some(f) = root.get_object("files.associations") {
            for &(mut key, ref value) in f.iter() {
                if !key.contains('/') {
                    key = arena_format!(&*scratch, "**/{key}").leak();
                }

                let Some(id) = value.as_str() else {
                    return Err(apperr::Error::SettingsInvalid("files.associations"));
                };
                let Some(language) = LANGUAGES.iter().find(|lang| lang.id == id) else {
                    return Err(apperr::Error::SettingsInvalid("language ID"));
                };

                self.file_associations.push((key.to_string(), language));
            }
        }

        Ok(())
    }

    fn load_recent_files(&mut self) {
        // The list is a mere convenience, so any errors are ignored.
        let scratch = scratch_arena(None);
        let Ok(str) = read_to_string(&scratch, self.path.with_file_name(RECENT_FILES_NAME)) else {
            return;
        };
        for line in str.lines().take(RECENT_FILES_MAX) {
            if Path::new(line).is_absolute() {
                self.recent_files.push(DisplayablePathBuf::from(line));
            }
        }
    }

    /// Moves the given absolute, normalized path to the front of the recent files and persists them.
    pub fn record_recent_file(path: &Path) {
        // Our line-based storage format only supports UTF-8 paths without newlines.
        let Some(str) = path.to_str().filter(|s| !s.contains('\n')) else {
            return;
        };

        let s = &mut *SETTINGS.0.borrow_mut();
        s.recent_files.retain(|p| p.as_path() != path);
        s.recent_files.insert(0, DisplayablePathBuf::from(str));
        s.recent_files.truncate(RECENT_FILES_MAX);

        if s.path.as_os_str().is_empty() {
            return;
        }

        let mut contents = String::new();
        for p in &s.recent_files {
            contents.push_str(p.as_str());
            contents.push('\n');
        }

        let path = s.path.with_file_name(RECENT_FILES_NAME);
        if let Some(parent) = path.parent() {
            _ = std::fs::create_dir_all(parent);
        }
        _ = std::fs::write(path, contents);
    }
}

fn settings_json_path() -> Option<PathBuf> {
    let mut config_dir = config_dir()?;
    config_dir.push("settings.json");
    Some(config_dir)
}

fn config_dir() -> Option<PathBuf> {
    fn var_path(key: &str) -> Option<PathBuf> {
        std::env::var_os(key).map(PathBuf::from)
    }

    fn push(mut path: PathBuf, suffix: &str) -> PathBuf {
        path.push(suffix);
        path
    }

    #[cfg(target_os = "windows")]
    {
        var_path("APPDATA").map(|p| push(p, "Microsoft\\Edit"))
    }
    #[cfg(any(target_os = "macos", target_os = "ios"))]
    {
        var_path("HOME").map(|p| push(p, "Library/Application Support/com.microsoft.edit"))
    }
    #[cfg(not(any(target_os = "windows", target_os = "macos", target_os = "ios")))]
    {
        var_path("XDG_CONFIG_HOME")
            .or_else(|| var_path("HOME").map(|p| push(p, ".config")))
            .map(|p| push(p, "msedit"))
    }
}
