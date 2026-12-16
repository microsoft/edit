use std::path::PathBuf;

use edit::arena::{arena_format, read_to_string, scratch_arena};
use edit::buffer::TextBuffer;
use edit::cell::{Ref, SemiRefCell};
use edit::json;
use edit::lsh::{LANGUAGES, Language};

use crate::apperr;

pub struct Settings {
    pub path: PathBuf,
    pub file_associations: Vec<(String, &'static Language)>,
    pub scroll_beyond_last_line: bool,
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
            file_associations: Vec::new(),
            scroll_beyond_last_line: true,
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

        if let Some(scroll_beyond_last_line) = parse_scroll_beyond_last_line(root)? {
            self.scroll_beyond_last_line = scroll_beyond_last_line;
        }

        Ok(())
    }
}

fn parse_scroll_beyond_last_line(root: json::Object<'_>) -> apperr::Result<Option<bool>> {
    let Some(value) = root.get("editor.scrollBeyondLastLine") else {
        return Ok(None);
    };
    value.as_bool().map(Some).ok_or(apperr::Error::SettingsInvalid("editor.scrollBeyondLastLine"))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse_scroll_setting(input: &str) -> apperr::Result<Option<bool>> {
        let scratch = scratch_arena(None);
        let json = json::parse(&scratch, input)
            .map_err(|_| apperr::Error::SettingsInvalid("Invalid JSON"))?;
        let root = json.as_object().ok_or(apperr::Error::SettingsInvalid("Non-object root"))?;
        parse_scroll_beyond_last_line(root)
    }

    #[test]
    fn test_scroll_beyond_last_line_defaults_to_true() {
        assert!(Settings::new().scroll_beyond_last_line);
        assert_eq!(parse_scroll_setting("{}").unwrap(), None);
    }

    #[test]
    fn test_scroll_beyond_last_line_setting_values() {
        assert_eq!(
            parse_scroll_setting(r#"{"editor.scrollBeyondLastLine":true}"#).unwrap(),
            Some(true)
        );
        assert_eq!(
            parse_scroll_setting(r#"{"editor.scrollBeyondLastLine":false}"#).unwrap(),
            Some(false)
        );
        assert!(parse_scroll_setting(r#"{"editor.scrollBeyondLastLine":"false"}"#).is_err());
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
