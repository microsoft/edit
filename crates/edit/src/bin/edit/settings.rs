use std::path::PathBuf;

use edit::arena::{arena_format, read_to_string, scratch_arena};
use edit::buffer::TextBuffer;
use edit::cell::{Ref, SemiRefCell};
use edit::framebuffer::CursorStyle;
use edit::json;
use edit::lsh::{LANGUAGES, Language};

use crate::apperr;

pub struct Settings {
    pub path: PathBuf,
    pub auto_indent: bool,
    pub trim_auto_whitespace: bool,
    pub file_associations: Vec<(String, Option<&'static Language>)>,
    pub scroll_beyond_last_line: bool,
    pub cursor_style: CursorStyle,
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
        Settings {
            path: PathBuf::new(),
            auto_indent: true,
            trim_auto_whitespace: true,
            file_associations: Vec::new(),
            scroll_beyond_last_line: true,
            cursor_style: CursorStyle::Line,
        }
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

        if let Some(value) = root.get("editor.autoIndent") {
            self.auto_indent = match value.as_str() {
                Some("keep") => true,
                Some("none") => false,
                _ => return Err(apperr::Error::SettingsInvalid("editor.autoIndent")),
            };
        }
        if let Some(value) = root.get("editor.trimAutoWhitespace") {
            self.trim_auto_whitespace = value
                .as_bool()
                .ok_or(apperr::Error::SettingsInvalid("editor.trimAutoWhitespace"))?;
        }

        if let Some(f) = root.get_object("files.associations") {
            for &(mut key, ref value) in f.iter() {
                if !key.contains('/') {
                    key = arena_format!(&*scratch, "**/{key}").leak();
                }

                let Some(id) = value.as_str() else {
                    return Err(apperr::Error::SettingsInvalid("files.associations"));
                };
                let language = if id == "plaintext" {
                    None
                } else {
                    match LANGUAGES.iter().find(|lang| lang.id == id) {
                        None => return Err(apperr::Error::SettingsInvalid("language ID")),
                        l => l,
                    }
                };

                self.file_associations.push((key.to_string(), language));
            }
        }

        if let Some(value) = root.get("editor.scrollBeyondLastLine") {
            self.scroll_beyond_last_line = value
                .as_bool()
                .ok_or(apperr::Error::SettingsInvalid("editor.scrollBeyondLastLine"))?;
        }

        if let Some(value) = root.get("editor.cursorStyle") {
            self.cursor_style = match value.as_str() {
                Some("line") => CursorStyle::Line,
                Some("block") => CursorStyle::Block,
                Some("underline") => CursorStyle::Underline,
                _ => return Err(apperr::Error::SettingsInvalid("editor.cursorStyle")),
            };
        }

        Ok(())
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
