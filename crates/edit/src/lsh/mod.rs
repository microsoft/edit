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

pub fn process_file_associations<T, L>(associations: &[(T, L)], path: &Path) -> Option<L>
where
    T: AsRef<[u8]>,
    L: Copy,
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
    fn test_dockerfile_associations() {
        // Documents are matched by their full path.
        let id = |p: &str| process_file_associations(FILE_ASSOCIATIONS, Path::new(p)).map(|l| l.id);

        for path in [
            "/src/Dockerfile",
            "/src/dockerfile",
            "/src/Dockerfile.dev",
            "/src/web.dockerfile",
            "/src/Containerfile",
            "/src/Containerfile.prod",
            "/src/web.Containerfile",
        ] {
            assert_eq!(id(path), Some("dockerfile"), "{path}");
        }

        assert_eq!(id("/src/NotADockerfile"), None);
        assert_eq!(id("/src/Dockerfiles/README.md"), Some("markdown"));
    }
}
