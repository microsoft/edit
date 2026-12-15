// Copyright (c) Microsoft Corporation.
// Licensed under the MIT License.

use std::ffi::{OsStr, OsString};
use std::iter::Peekable;
#[cfg(unix)]
use std::os::unix::ffi::OsStringExt;
use std::path::{Path, PathBuf};

use edit::helpers::Point;
use edit::icu::Encoding;

use crate::documents::{InitialDocumentSettings, parse_filename_goto};

#[derive(Debug, Default)]
pub struct Arguments {
    pub help: bool,
    pub version: bool,
    pub settings: InitialDocumentSettings,
    pub files: Vec<(PathBuf, Option<Point>)>,
}

pub fn needs_encoding_catalog(args: &[OsString]) -> bool {
    let mut args = args.iter();
    while let Some(arg) = args.next() {
        if arg == "--"
            || arg == "-"
            || arg == "-h"
            || arg == "--help"
            || arg == "-v"
            || arg == "--version"
        {
            break;
        }
        if arg == "-g" || arg == "--goto" {
            args.next();
            continue;
        }
        if arg == "--encoding" || arg.to_str().is_some_and(|s| s.starts_with("--encoding=")) {
            return true;
        }
    }
    false
}

pub fn parse(
    args: impl IntoIterator<Item = OsString>,
    encodings: &[Encoding],
) -> Result<Arguments, String> {
    let mut args = args.into_iter().peekable();
    let mut parsed = Arguments::default();
    let mut parse_options = true;

    while let Some(arg) = args.next() {
        if parse_options {
            if arg == "--" {
                parse_options = false;
                continue;
            }
            if arg == "-" {
                parsed.files.clear();
                break;
            }
            if arg == "-h" || arg == "--help" || (cfg!(windows) && arg == "/?") {
                parsed.help = true;
                break;
            }
            if arg == "-v" || arg == "--version" {
                parsed.version = true;
                break;
            }
            let inline_goto = inline_goto_value(&arg);
            if arg == "-g" || arg == "--goto" || inline_goto.is_some() {
                let value = take_os_value(&mut args, inline_goto, "--goto")?;
                let (path, goto) = parse_filename_goto(Path::new(&value));
                parsed.files.push((path.to_path_buf(), goto));
                continue;
            }

            if let Some(option) = arg.to_str()
                && let Some(long_option) = option.strip_prefix("--")
            {
                let (name, inline) = long_option
                    .split_once('=')
                    .map_or((long_option, None), |(name, value)| (name, Some(value)));

                match name {
                    "lineterminator" => {
                        let value = take_value(&mut args, inline, "--lineterminator")?;
                        parsed.settings.line_terminator_crlf =
                            Some(match value.to_ascii_lowercase().as_str() {
                                "lf" => false,
                                "crlf" => true,
                                _ => {
                                    return Err(format!(
                                        "unsupported line terminator {value:?}; expected LF or CRLF"
                                    ));
                                }
                            });
                        continue;
                    }
                    "encoding" => {
                        let value = take_value(&mut args, inline, "--encoding")?;
                        let Some(encoding) = find_encoding(&value, encodings) else {
                            return Err(format!("unsupported encoding {value:?}"));
                        };
                        parsed.settings.output_encoding = Some(encoding);
                        continue;
                    }
                    "tabs" => {
                        if inline.is_some() {
                            return Err("--tabs does not take a value".to_owned());
                        }
                        parsed.settings.indent_with_tabs = Some(true);
                        continue;
                    }
                    "tabwidth" => {
                        let value = take_value(&mut args, inline, "--tabwidth")?;
                        let width =
                            value.parse::<u8>().ok().filter(|width| (1..=8).contains(width));
                        let Some(width) = width else {
                            return Err(format!(
                                "invalid tab width {value:?}; expected an integer from 1 to 8"
                            ));
                        };
                        parsed.settings.tab_width = Some(width.into());
                        continue;
                    }
                    _ => return Err(format!("unrecognized option {arg:?}")),
                }
            }

            if arg.as_encoded_bytes().starts_with(b"-") {
                return Err(format!("unrecognized option {arg:?}"));
            }
        }

        parsed.files.push((PathBuf::from(arg), None));
    }

    Ok(parsed)
}

fn take_value(
    args: &mut Peekable<impl Iterator<Item = OsString>>,
    inline: Option<&str>,
    option: &str,
) -> Result<String, String> {
    let value = take_os_value(args, inline.map(OsString::from), option)?;
    if value.to_str().is_some_and(|s| s.starts_with('-')) {
        return Err(format!("missing value for {option}"));
    }
    value.into_string().map_err(|_| format!("value for {option} must be valid UTF-8"))
}

fn take_os_value(
    args: &mut Peekable<impl Iterator<Item = OsString>>,
    inline: Option<OsString>,
    option: &str,
) -> Result<OsString, String> {
    let value =
        inline.or_else(|| args.next()).ok_or_else(|| format!("missing value for {option}"))?;
    if value.as_encoded_bytes().is_empty() {
        return Err(format!("missing value for {option}"));
    }
    Ok(value)
}

fn inline_goto_value(arg: &OsStr) -> Option<OsString> {
    #[cfg(unix)]
    let value = arg.as_encoded_bytes().strip_prefix(b"--goto=")?;
    #[cfg(unix)]
    {
        Some(OsString::from_vec(value.to_vec()))
    }
    #[cfg(not(unix))]
    {
        arg.to_str()?.strip_prefix("--goto=").map(OsString::from)
    }
}

fn find_encoding(name: &str, encodings: &[Encoding]) -> Option<&'static str> {
    encodings
        .iter()
        .find(|encoding| {
            encoding.label.eq_ignore_ascii_case(name)
                || encoding.canonical.eq_ignore_ascii_case(name)
        })
        .map(|encoding| encoding.canonical)
}

#[cfg(test)]
mod tests {
    use super::*;

    const ENCODINGS: [Encoding; 2] = [
        Encoding { label: "UTF-8", canonical: "UTF-8" },
        Encoding { label: "UTF-16LE", canonical: "UTF-16LE" },
    ];

    fn parse(args: &[&str]) -> Result<Arguments, String> {
        super::parse(args.iter().map(OsString::from), &ENCODINGS)
    }

    #[test]
    fn test_defaults_and_file_arguments() {
        let parsed = parse(&["file.txt", "second.txt"]).unwrap();

        assert_eq!(
            parsed.files,
            [(PathBuf::from("file.txt"), None), (PathBuf::from("second.txt"), None)]
        );
        assert_eq!(parsed.settings, InitialDocumentSettings::default());
        assert!(!parsed.help);
        assert!(!parsed.version);
    }

    #[test]
    fn test_setting_arguments() {
        let parsed = parse(&[
            "--lineterminator=LF",
            "--encoding",
            "utf-16le",
            "--tabs",
            "--tabwidth=3",
            "file.txt",
        ])
        .unwrap();

        assert_eq!(
            parsed.settings,
            InitialDocumentSettings {
                line_terminator_crlf: Some(false),
                output_encoding: Some("UTF-16LE"),
                indent_with_tabs: Some(true),
                tab_width: Some(3),
            }
        );
        assert_eq!(parsed.files, [(PathBuf::from("file.txt"), None)]);
    }

    #[test]
    fn test_invalid_setting_values() {
        for args in [
            &["--lineterminator", "CR"][..],
            &["--encoding", "not-an-encoding"],
            &["--tabwidth", "0"],
            &["--tabwidth", "9"],
            &["--tabwidth", "four"],
        ] {
            assert!(parse(args).is_err(), "{args:?}");
        }
    }

    #[test]
    fn test_missing_values_and_unknown_options() {
        for args in [
            &["--lineterminator"][..],
            &["--encoding"],
            &["--tabs", "--tabwidth"],
            &["--tabwidth"],
            &["--goto"],
        ] {
            assert!(parse(args).is_err(), "{args:?}");
        }

        assert!(parse(&["--unknown"]).unwrap_err().contains("unrecognized option"));
    }

    #[test]
    fn test_option_terminator_and_goto() {
        let parsed = parse(&["-g", "file.txt:4:2", "--", "--not-an-option"]).unwrap();

        assert_eq!(
            parsed.files,
            [
                (PathBuf::from("file.txt"), Some(Point { x: 2, y: 4 })),
                (PathBuf::from("--not-an-option"), None),
            ]
        );
    }

    #[cfg(unix)]
    #[test]
    fn test_goto_preserves_non_utf8_paths() {
        use std::os::unix::ffi::OsStrExt;

        for args in [
            vec![OsString::from("-g"), OsString::from_vec(b"file-\xff.txt:4".to_vec())],
            vec![OsString::from_vec(b"--goto=file-\xff.txt:4".to_vec())],
        ] {
            let parsed = super::parse(args, &ENCODINGS).unwrap();
            assert_eq!(parsed.files[0].0.as_os_str().as_bytes(), b"file-\xff.txt");
            assert_eq!(parsed.files[0].1, Some(Point { x: 1, y: 4 }));
        }
    }

    #[test]
    fn test_encoding_catalog_is_lazy() {
        let args = [OsString::from("--help"), OsString::from("--encoding=UTF-8")];
        assert!(!needs_encoding_catalog(&args));

        let args = [OsString::from("--"), OsString::from("--encoding=UTF-8")];
        assert!(!needs_encoding_catalog(&args));

        let args = [OsString::from("--encoding=UTF-8")];
        assert!(needs_encoding_catalog(&args));
    }
}
