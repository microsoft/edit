// Copyright (c) Microsoft Corporation.
// Licensed under the MIT License.

#![cfg_attr(
    target_arch = "loongarch64",
    feature(stdarch_loongarch, stdarch_loongarch_feature_detection, loongarch_target_feature),
    allow(clippy::incompatible_msrv)
)]
#![allow(clippy::missing_transmute_annotations, clippy::new_without_default, stable_features)]

pub mod alloc;
pub mod arena;
pub mod base64;
pub mod buffer;
pub mod cell;
pub mod clipboard;
pub mod collections;
pub mod document;
pub mod float;
pub mod framebuffer;
pub mod fuzzy;
pub mod hash;
pub mod helpers;
pub mod icu;
pub mod input;
pub mod json;
pub mod lsh;
pub mod maybe_owned;
pub mod oklab;
pub mod palette;
pub mod path;
pub mod simd;
pub mod sys;
pub mod tui;
pub mod unicode;
pub mod vt;
