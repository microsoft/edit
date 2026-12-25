// Copyright (c) Microsoft Corporation.
// Licensed under the MIT License.

include!(concat!(env!("OUT_DIR"), "/lsh_definitions.rs"));

#[cfg(test)]
mod tests {
    use std::path::Path;

    use super::*;
    use crate::lsh::process_file_associations;

    fn language_id(path: &str) -> Option<&'static str> {
        process_file_associations(FILE_ASSOCIATIONS, Path::new(path)).map(|l| l.id)
    }

    #[test]
    fn test_ninja_associations() {
        for path in ["/src/build.ninja", "/src/out/rules.ninja", "/src/BUILD.NINJA", "build.ninja"]
        {
            assert_eq!(language_id(path), Some("ninja"), "{path}");
        }

        for path in ["/src/build.ninja.d", "/src/ninja", "/src/ninja/README.md"] {
            assert_ne!(language_id(path), Some("ninja"), "{path}");
        }
    }
}
