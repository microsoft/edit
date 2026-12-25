// Copyright (c) Microsoft Corporation.
// Licensed under the MIT License.

//! Simple glob matching.
//!
//! Supported patterns:
//! - `*` matches any characters except for path separators, including an empty string.
//! - `**` matches any characters, including an empty string.
//!   For convenience, `/**/` also matches `/`.

use std::path::is_separator;

#[inline]
pub fn glob_match<P: AsRef<[u8]>, N: AsRef<[u8]>>(pattern: P, name: N) -> bool {
    glob(pattern.as_ref(), name.as_ref())
}

fn glob(pattern: &[u8], name: &[u8]) -> bool {
    fast_path(pattern, name).unwrap_or_else(|| slow_path(pattern, name))
}

// Fast-pass for the most common patterns:
// * Matching files by extension (e.g., **/*.rs)
// * Matching files by name (e.g., **/Cargo.toml)
fn fast_path(pattern: &[u8], name: &[u8]) -> Option<bool> {
    // In either case, the glob must start with "**/".
    let suffix = pattern.strip_prefix(b"**/")?;

    // Determine whether it's "**/" or "**/*".
    let (suffix, needs_dir_anchor) = match suffix {
        [b'*', rest @ ..] => (rest, false),
        _ => (suffix, true),
    };

    // Restrict down to anything we can handle with a suffix check.
    if suffix.is_empty() || suffix.contains(&b'*') {
        return None;
    }

    Some(
        match_path_suffix(name, suffix)
            && (
                // In case of "**/*extension" a simple suffix match is sufficient.
                !needs_dir_anchor
                // But for "**/filename" we need to ensure that path is either "filename"...
                || name.len() == suffix.len()
                // ...or that it is ".../filename".
                || is_separator(name[name.len() - suffix.len() - 1] as char)
            ),
    )
}

fn match_path_suffix(path: &[u8], suffix: &[u8]) -> bool {
    if path.len() < suffix.len() {
        return false;
    }

    let path = &path[path.len() - suffix.len()..];

    #[cfg(windows)]
    {
        suffix.iter().zip(path).all(|(&p, &n)| eq_path_byte(p, n))
    }

    #[cfg(not(windows))]
    path.eq_ignore_ascii_case(suffix)
}

fn eq_path_byte(pattern: u8, name: u8) -> bool {
    let name = if cfg!(windows) && name == b'\\' { b'/' } else { name };
    pattern.eq_ignore_ascii_case(&name)
}

// This code is based on https://research.swtch.com/glob.go
// It's not particularly fast, but it doesn't need to be. It doesn't run often.
#[cold]
fn slow_path(pattern: &[u8], name: &[u8]) -> bool {
    let mut px = 0;
    let mut nx = 0;
    let mut star = None;
    let mut double_star = None;

    while px < pattern.len() || nx < name.len() {
        if px < pattern.len() {
            match pattern[px] {
                b'*' => {
                    // Try to match at nx. If that doesn't work out, restart at nx+1 next.
                    star = Some((px, nx + 1));
                    px += 1;

                    if px < pattern.len() && pattern[px] == b'*' {
                        px += 1;
                        double_star = star.take();

                        // /**/ can match a single /, but only at a directory boundary.
                        if px >= 3
                            && px < pattern.len()
                            && pattern[px] == b'/'
                            && pattern[px - 3] == b'/'
                            && nx > 0
                            && is_separator(name[nx - 1] as char)
                        {
                            px += 1;
                        }
                    } else if nx == name.len() || is_separator(name[nx] as char) {
                        star = None;
                    }
                    continue;
                }
                c => {
                    if nx < name.len() && eq_path_byte(c, name[nx]) {
                        px += 1;
                        nx += 1;
                        continue;
                    }
                }
            }
        }

        // Once * runs out of room in this component, ** can still try a later one.
        if let Some((next_px, next_nx)) = star.or(double_star)
            && next_nx <= name.len()
        {
            px = next_px;
            nx = next_nx;
            continue;
        }

        return false;
    }

    true
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_glob_match() {
        let tests = [
            // Test cases from https://research.swtch.com/glob.go
            ("", "", true),
            ("x", "", false),
            ("", "x", false),
            ("abc", "abc", true),
            ("*", "abc", true),
            ("*c", "abc", true),
            ("*b", "abc", false),
            ("a*", "abc", true),
            ("b*", "abc", false),
            ("a*", "a", true),
            ("*a", "a", true),
            ("a*b*c*d*e*", "axbxcxdxe", true),
            ("a*b*c*d*e*", "axbxcxdxexxx", true),
            ("*x", "xxx", true),
            // Test cases from https://github.com/golang/go/blob/master/src/path/filepath/match_test.go
            ("a*", "ab/c", false),
            ("a*b", "a/b", false),
            ("a*/b", "abc/b", true),
            ("a*/b", "a/c/b", false),
            ("a*b*c*d*e*/f", "axbxcxdxe/f", true),
            ("a*b*c*d*e*/f", "axbxcxdxexxx/f", true),
            ("a*b*c*d*e*/f", "axbxcxdxe/xxx/f", false),
            ("a*b*c*d*e*/f", "axbxcxdxexxx/fff", false),
            // Single star (*)
            // - Empty string
            ("*", "", true),
            // - Anything else is covered above
            // Double star (**)
            // - Empty string
            ("**", "", true),
            ("a**", "a", true),
            ("**a", "a", true),
            // - Prefix
            ("**", "abc", true),
            ("**", "foo/baz/bar", true),
            ("**c", "abc", true),
            ("**b", "abc", false),
            // - Infix
            ("a**c", "ac", true),
            ("a**c", "abc", true),
            ("a**c", "abd", false),
            ("a**d", "abc", false),
            ("a**c", "a/bc", true),
            ("a**c", "ab/c", true),
            ("a**c", "a/b/c", true),
            // -- Infix with left separator
            ("a/**c", "ac", false),
            ("a/**c", "a/c", true),
            ("a/**c", "b/c", false),
            ("a/**c", "a/d", false),
            ("a/**c", "a/b/c", true),
            ("a/**c", "a/b/d", false),
            ("a/**c", "d/b/c", false),
            // -- Infix with right separator
            ("a**/c", "ac", false),
            ("a**/c", "a/c", true),
            ("a**/c", "b/c", false),
            ("a**/c", "a/d", false),
            ("a**/c", "a/b/c", true),
            ("a**/c", "a/b/d", false),
            ("a**/c", "d/b/c", false),
            // - Infix with two separators
            ("a/**/c", "ac", false),
            ("a/**/c", "a/c", true),
            ("a/**/c", "b/c", false),
            ("a/**/c", "a/d", false),
            ("a/**/c", "a/bc", false),
            ("a/**/c", "a/b/c", true),
            ("a/**/c", "a/b/d", false),
            ("a/**/c", "d/b/c", false),
            // - * + * is covered above
            // - * + **
            ("a*b**c", "abc", true),
            ("a*b**c", "aXbYc", true),
            ("a*b**c", "aXb/Yc", true),
            ("a*b**c", "aXbY/Yc", true),
            ("a*b**c", "aXb/Y/c", true),
            ("a*b**c", "a/XbYc", false),
            ("a*b**c", "aX/XbYc", false),
            ("a*b**c", "a/X/bYc", false),
            // - ** + *
            ("a**b*c", "abc", true),
            ("a**b*c", "aXbYc", true),
            ("a**b*c", "aXb/Yc", false),
            ("a**b*c", "aXbY/Yc", false),
            ("a**b*c", "aXb/Y/c", false),
            ("a**b*c", "a/XbYc", true),
            ("a**b*c", "aX/XbYc", true),
            ("a**b*c", "a/X/bYc", true),
            ("a**b*c", "a/b/bc", true),
            ("a/**/*c", "a/b/c", true),
            // - ** + **
            ("a**b**c", "abc", true),
            ("a**b**c", "aXbYc", true),
            ("a**b**c", "aXb/Yc", true),
            ("a**b**c", "aXbY/Yc", true),
            ("a**b**c", "aXb/Y/c", true),
            ("a**b**c", "aXbYc", true),
            ("a**b**c", "a/XbYc", true),
            ("a**b**c", "aX/XbYc", true),
            ("a**b**c", "a/X/bYc", true),
            // Case insensitivity
            ("*.txt", "file.TXT", true),
            ("**/*.rs", "dir/file.RS", true),
            // Optimized patterns: **/*.ext and **/name
            ("**/*.rs", "foo.rs", true),
            ("**/*.rs", "dir/foo.rs", true),
            ("**/*.rs", "dir/sub/foo.rs", true),
            ("**/*.rs", "foo.txt", false),
            ("**/*.rs", "dir/foo.txt", false),
            ("**/Cargo.toml", "Cargo.toml", true),
            ("**/Cargo.toml", "dir/Cargo.toml", true),
            ("**/Cargo.toml", "dir/sub/Cargo.toml", true),
            ("**/Cargo.toml", "Cargo.lock", false),
            ("**/Cargo.toml", "dir/Cargo.lock", false),
            // Platform-specific separators
            ("a*b", r"a\b", !cfg!(windows)),
            ("a/**/c", r"a\c", cfg!(windows)),
            (r"a\b", r"a\b", !cfg!(windows)),
            ("**/a/b", r"a\b", cfg!(windows)),
            (r"**/a\b", "a/b", false),
        ];

        for (pattern, name, expected) in tests {
            let result = glob_match(pattern, name);
            assert_eq!(
                result, expected,
                "test case ({:?}, {:?}, {}) failed, got {}",
                pattern, name, expected, result
            );
        }
    }
}
