// Copyright (c) Microsoft Corporation.
// Licensed under the MIT License.

//! Path related helpers.

use std::borrow::Cow;
use std::ffi::{OsStr, OsString};
use std::path::{Component, MAIN_SEPARATOR_STR, Path, PathBuf};

use crate::simd::memchr2;

/// Expands a leading `~` and environment variables (`%NAME%` on Windows, `$NAME`/`${NAME}` elsewhere).
/// Unknown and empty variables are left as-is.
pub fn expand(path: &Path) -> Cow<'_, Path> {
    expand_with(path, |name| std::env::var_os(name))
}

fn expand_with(path: &Path, get_var: impl Fn(&OsStr) -> Option<OsString>) -> Cow<'_, Path> {
    const WINDOWS: bool = cfg!(windows);
    const INDUCER: u8 = if WINDOWS { b'%' } else { b'$' };
    const HOME: &str = if WINDOWS { "USERPROFILE" } else { "HOME" };

    let bytes = path.as_os_str().as_encoded_bytes();
    // SAFETY: All split points are adjacent to an ASCII byte,
    // which is always a char boundary in UTF-8 and WTF-8.
    let slice =
        |beg: usize, end: usize| unsafe { OsStr::from_encoded_bytes_unchecked(&bytes[beg..end]) };
    let get = |name: &OsStr| get_var(name).filter(|v| !v.is_empty());
    let mut res = OsString::new();
    let mut beg = 0;

    // Replace a lone "~" or leading "~/" with $HOME.
    if bytes.first() == Some(&b'~')
        && match bytes.get(1) {
            None | Some(b'/') => true,
            Some(b'\\') => WINDOWS,
            _ => false,
        }
        && let Some(home) = get(OsStr::new(HOME))
    {
        res.push(home);
        beg = 1;
    }

    // Replace $NAME and ${NAME} (or %NAME% on Windows) with the corresponding env var.
    let mut off = beg;
    loop {
        // Find the next $/%.
        off = memchr2(INDUCER, INDUCER, bytes, off);
        if off >= bytes.len() {
            break;
        }

        // The start of the variable reference (the $ or % character).
        let var_beg = off;
        off += 1;
        let mut name_beg = off;

        let name_end = if WINDOWS {
            // Windows: Easy, look for closing %.
            let name_end = memchr2(INDUCER, INDUCER, bytes, off);
            if name_end >= bytes.len() {
                break;
            }
            off = name_end + 1;
            name_end
        } else if bytes.get(off) == Some(&b'{') {
            // If it starts with "${" look for the closing "}" and consume it too.
            off += 1;
            name_beg = off;

            let name_end = memchr2(b'}', b'}', bytes, off);
            if name_end >= bytes.len() {
                // Unclosed "${". Continue scanning after it.
                continue;
            }

            off = name_end + 1;
            name_end
        } else {
            // Otherwise, we gobble 1 standard issue variable name.
            let rest = &bytes[name_beg..];
            off = name_beg
                + rest
                    .iter()
                    .position(|&b| !b.is_ascii_alphanumeric() && b != b'_')
                    .unwrap_or(rest.len());
            off
        };

        // If the key is empty ("%%") or could not be found we won't replace it.
        if name_beg < name_end
            // On Windows, don't expand hidden variables such as "=C:",
            // just like ExpandEnvironmentStringsW.
            && (!WINDOWS || bytes[name_beg] != b'=')
            && let Some(value) = get(slice(name_beg, name_end))
        {
            res.push(slice(beg, var_beg));
            res.push(value);
            beg = off;
        } else {
            // On failure we retry from the end of the name, because
            // "%%FOO%" with FOO=foo should result in "%foo".
            off = name_end;
        }
    }

    if res.is_empty() {
        Cow::Borrowed(path)
    } else {
        res.push(slice(beg, bytes.len()));
        Cow::Owned(res.into())
    }
}

/// Normalizes a given path by removing redundant components.
/// The given path must be absolute (e.g. by joining it with the current working directory).
pub fn normalize(path: &Path) -> PathBuf {
    let mut res = PathBuf::with_capacity(path.as_os_str().as_encoded_bytes().len());
    let mut root_len = 0;

    for component in path.components() {
        match component {
            Component::Prefix(p) => res.push(p.as_os_str()),
            Component::RootDir => {
                res.push(OsStr::new(MAIN_SEPARATOR_STR));
                root_len = res.as_os_str().as_encoded_bytes().len();
            }
            Component::CurDir => {}
            Component::ParentDir => {
                // Get the length up to the parent directory
                if let Some(len) = res
                    .parent()
                    .map(|p| p.as_os_str().as_encoded_bytes().len())
                    // Ensure we don't pop the root directory
                    && len >= root_len
                {
                    // Pop the last component from `res`.
                    //
                    // This can be replaced with a plain `res.as_mut_os_string().truncate(len)`
                    // once `os_string_truncate` is stabilized (#133262).
                    let mut bytes = res.into_os_string().into_encoded_bytes();
                    bytes.truncate(len);
                    res = PathBuf::from(unsafe { OsString::from_encoded_bytes_unchecked(bytes) });
                }
            }
            Component::Normal(p) => res.push(p),
        }
    }

    res
}

#[cfg(test)]
mod tests {
    use std::ffi::OsString;
    use std::path::Path;

    use super::*;

    fn expand_test(cases: &[(&str, &str)]) {
        let get_var = |name: &OsStr| match name.to_str()? {
            "HOME" => Some("/home/me".into()),
            "USERPROFILE" => Some(r"C:\Users\me".into()),
            "ProgramFiles(x86)" => Some(r"C:\Program Files (x86)".into()),
            "X_1" => Some("$HOME%HOME%".into()),
            "EMPTY" => Some(OsString::new()),
            "=C:" => Some(r"C:\Windows".into()),
            _ => None,
        };
        for &(input, expected) in cases {
            let actual = expand_with(Path::new(input), get_var);
            assert_eq!(actual.as_os_str(), expected, "input: {input:?}");
        }
    }

    #[cfg(unix)]
    #[test]
    fn test_expand_unix() {
        expand_test(&[
            ("~", "/home/me"),
            ("~/a", "/home/me/a"),
            ("~user/a", "~user/a"),
            ("a/~", "a/~"),
            ("$HOME/a", "/home/me/a"),
            ("a$HOME", "a/home/me"),
            ("$X_1.$X_1", "$HOME%HOME%.$HOME%HOME%"),
            ("$HOME$HOME", "/home/me/home/me"),
            ("$", "$"),
            ("$$HOME", "$/home/me"),
            ("$1", "$1"),
            ("$MISSING/$EMPTY/%HOME%", "$MISSING/$EMPTY/%HOME%"),
            ("~/$MISSING", "/home/me/$MISSING"),
            //
            ("${HOME}", "/home/me"),
            ("a${HOME}b", "a/home/meb"),
            ("${HOME}${HOME}", "/home/me/home/me"),
            ("${ProgramFiles(x86)}", r"C:\Program Files (x86)"),
            ("$${HOME}", "$/home/me"),
            ("${}$HOME", "${}/home/me"),
            ("${MISSING}$HOME", "${MISSING}/home/me"),
            ("${EMPTY}${HOME}", "${EMPTY}/home/me"),
            ("${A$HOME}", "${A$HOME}"),
            ("${", "${"),
            ("${HOME", "${HOME"),
            ("${/$HOME", "${//home/me"),
            ("$HOME}", "/home/me}"),
        ]);
    }

    #[cfg(windows)]
    #[test]
    fn test_expand_windows() {
        expand_test(&[
            ("~", r"C:\Users\me"),
            (r"~\a", r"C:\Users\me\a"),
            ("~/a", r"C:\Users\me/a"),
            (r"%ProgramFiles(x86)%\a", r"C:\Program Files (x86)\a"),
            ("%HOME%%HOME%", "/home/me/home/me"),
            ("%X_1%", "$HOME%HOME%"),
            ("%", "%"),
            ("%%HOME%", "%/home/me"),
            ("50%HOME%", "50/home/me"),
            ("a%MISSING%HOME%", "a%MISSING/home/me"),
            ("%EMPTY%%BAD=%$HOME", "%EMPTY%%BAD=%$HOME"),
            ("%=C:%", "%=C:%"),
        ]);
    }

    fn norm(s: &str) -> OsString {
        normalize(Path::new(s)).into_os_string()
    }

    #[cfg(unix)]
    #[test]
    fn test_unix() {
        assert_eq!(norm("/a/b/c"), "/a/b/c");
        assert_eq!(norm("/a/b/c/"), "/a/b/c");
        assert_eq!(norm("/a/./b"), "/a/b");
        assert_eq!(norm("/a/b/../c"), "/a/c");
        assert_eq!(norm("/../../a"), "/a");
        assert_eq!(norm("/../"), "/");
        assert_eq!(norm("/a//b/c"), "/a/b/c");
        assert_eq!(norm("/a/b/c/../../../../d"), "/d");
        assert_eq!(norm("//"), "/");
    }

    #[cfg(windows)]
    #[test]
    fn test_windows() {
        assert_eq!(norm(r"C:\a\b\c"), r"C:\a\b\c");
        assert_eq!(norm(r"C:\a\b\c\"), r"C:\a\b\c");
        assert_eq!(norm(r"C:\a\.\b"), r"C:\a\b");
        assert_eq!(norm(r"C:\a\b\..\c"), r"C:\a\c");
        assert_eq!(norm(r"C:\..\..\a"), r"C:\a");
        assert_eq!(norm(r"C:\..\"), r"C:\");
        assert_eq!(norm(r"C:\a\\b\c"), r"C:\a\b\c");
        assert_eq!(norm(r"C:/a\b/c"), r"C:\a\b\c");
        assert_eq!(norm(r"C:\a\b\c\..\..\..\..\d"), r"C:\d");
        assert_eq!(norm(r"\\server\share\path"), r"\\server\share\path");
    }
}
