// Copyright (c) Microsoft Corporation.
// Licensed under the MIT License.

//! Microsoft Edit's adapter to LSH.

pub mod cache;
mod definitions;
mod highlighter;

use std::path::Path;

pub use definitions::{FILE_ASSOCIATIONS, HighlightKind, LANGUAGES};
pub use highlighter::*;
use lsh::glob::glob_match;
pub use lsh::runtime::Language;

pub fn process_file_associations<T>(
    associations: &[(T, &'static Language)],
    path: &Path,
) -> Option<&'static Language>
where
    T: AsRef<[u8]>,
{
    let path = path.as_os_str().as_encoded_bytes();

    for a in associations {
        if glob_match(a.0.as_ref(), path) {
            return Some(a.1);
        }
    }

    None
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn desktop_files_use_properties_highlighting() {
        let path = Path::new("assets/highlighting-tests/edit.desktop");
        let language = process_file_associations(FILE_ASSOCIATIONS, path).unwrap();
        assert_eq!(language.id, "properties");

        let entry: &[u8] = include_bytes!("../../../../assets/highlighting-tests/edit.desktop");
        let mut highlighter = Highlighter::new(&entry, language);
        let arena = crate::arena::scratch_arena(None);
        assert_eq!(highlighter.parse_next_line(&arena)[0].kind, HighlightKind::MetaHeader);
        assert_eq!(highlighter.parse_next_line(&arena)[0].kind, HighlightKind::Comment);
        for key in ["Type", "Name", "Name[fr]", "Exec", "Terminal"] {
            let spans = highlighter.parse_next_line(&arena);
            assert_eq!(spans[0].kind, HighlightKind::Variable);
            assert_eq!(&entry[spans[0].start..spans[1].start], key.as_bytes());
        }
    }
}
