// Copyright (c) Microsoft Corporation.
// Licensed under the MIT License.

//! Terminal color palette detection.
//!
//! Terminals that support the "color palette update notifications" extension
//! (Contour, Ghostty, Kitty, VTE, tmux, ...) send a DSR message whenever the
//! user changes the terminal's color scheme, provided we enabled mode 2031.

use crate::framebuffer::{DEFAULT_THEME, INDEXED_COLORS_COUNT, IndexedColor};
use crate::oklab::StraightRgba;

/// The 18 colors of the palette: 16 indexed colors plus foreground and background.
pub type Colors = [StraightRgba; INDEXED_COLORS_COUNT];

/// The OSC queries for the 16 indexed colors and the default foreground/background colors.
pub const QUERY: &str = concat!(
    // OSC 4 color table requests for indices 0 through 15 (base colors).
    "\x1b]4;0;?;1;?;2;?;3;?;4;?;5;?;6;?;7;?\x07",
    "\x1b]4;8;?;9;?;10;?;11;?;12;?;13;?;14;?;15;?\x07",
    // OSC 10 and 11 queries for the current foreground and background colors.
    "\x1b]10;?\x07\x1b]11;?\x07",
);

/// Parses a reply to one of our OSC palette queries ("4;<index>;rgb:...", "10;rgb:...", "11;rgb:...").
///
/// Returns the palette index and the color.
pub fn parse_osc_reply(data: &str) -> Option<(usize, StraightRgba)> {
    let mut parts = data.split_terminator(';');
    let index = match parts.next()? {
        "4" => parts.next()?.parse::<usize>().ok().filter(|&index| index < 16)?,
        "10" => IndexedColor::Foreground as usize,
        "11" => IndexedColor::Background as usize,
        _ => return None,
    };

    let mut components = parts.next()?.strip_prefix("rgb:")?.split_terminator('/');
    let r = parse_component(components.next()?)?;
    let g = parse_component(components.next()?)?;
    let b = parse_component(components.next()?)?;
    if components.next().is_some() {
        return None;
    }

    Some((index, StraightRgba::from_rgba(r << 24 | g << 16 | b << 8 | 0xff)))
}

fn parse_component(component: &str) -> Option<u32> {
    if !matches!(component.len(), 2 | 4) || !component.bytes().all(|b| b.is_ascii_hexdigit()) {
        return None;
    }
    let value = u32::from_str_radix(component, 16).ok()?;
    Some(match component.len() {
        2 => value,
        // Round from 16 bits to 8 bits.
        _ => (value * 0xff + 0x7fff) / 0xffff,
    })
}

/// Accumulates the palette colors reported by the terminal.
pub struct Palette {
    colors: Colors,
    received: u32,
    osc: String,
}

impl Palette {
    pub fn new() -> Self {
        Self { colors: DEFAULT_THEME, received: 0, osc: String::new() }
    }

    /// Forgets all colors received so far, e.g. before re-querying the terminal.
    pub fn reset(&mut self) {
        self.colors = DEFAULT_THEME;
        self.received = 0;
        self.osc.clear();
    }

    /// Feeds an OSC token to the palette. The token may be split into multiple
    /// parts, which is indicated by `partial`.
    ///
    /// Returns `true` if this completed the palette.
    pub fn handle_osc(&mut self, data: &str, partial: bool) -> bool {
        if partial {
            self.osc.push_str(data);
            return false;
        }

        let parsed = if self.osc.is_empty() {
            parse_osc_reply(data)
        } else {
            self.osc.push_str(data);
            let parsed = parse_osc_reply(&self.osc);
            self.osc.clear();
            parsed
        };

        if let Some((index, color)) = parsed {
            self.colors[index] = color;
            self.received |= 1 << index;
        }
        self.is_complete()
    }

    /// Returns `true` if all colors have been received.
    pub fn is_complete(&self) -> bool {
        self.received == (1u32 << INDEXED_COLORS_COUNT) - 1
    }

    pub fn colors(&self) -> Colors {
        self.colors
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn color(rgb: u32) -> StraightRgba {
        StraightRgba::from_rgba(rgb << 8 | 0xff)
    }

    #[test]
    fn parses_indexed_color_replies() {
        let (index, rgba) = parse_osc_reply("4;1;rgb:be/2c/21").unwrap();
        assert_eq!(index, 1);
        assert_eq!(rgba.to_rgba(), color(0xbe2c21).to_rgba());

        let (index, rgba) = parse_osc_reply("4;15;rgb:ffff/8000/0000").unwrap();
        assert_eq!(index, 15);
        assert_eq!(rgba.to_rgba(), color(0xff8000).to_rgba());
    }

    #[test]
    fn parses_foreground_and_background_replies() {
        let (index, rgba) = parse_osc_reply("10;rgb:1234/5678/9abc").unwrap();
        assert_eq!(index, IndexedColor::Foreground as usize);
        assert_eq!(rgba.to_rgba(), color(0x12569a).to_rgba());

        let (index, rgba) = parse_osc_reply("11;rgb:d0/d1/d2").unwrap();
        assert_eq!(index, IndexedColor::Background as usize);
        assert_eq!(rgba.to_rgba(), color(0xd0d1d2).to_rgba());
    }

    #[test]
    fn rejects_malformed_replies() {
        for reply in [
            "",
            "0;title",
            "4",
            "4;rgb:be/2c/21",
            "4;16;rgb:be/2c/21",
            "4;1;notrgb:be/2c/21",
            "4;1;rgb:be/2c",
            "4;1;rgb:be/2c/21/01",
            "4;1;rgb:be/zz/21",
            "4;1;rgb:be/2c2/21",
            "4;1;rgb:+b/2c/21",
        ] {
            assert!(parse_osc_reply(reply).is_none(), "accepted {reply:?}");
        }
    }

    #[test]
    fn completes_once_all_colors_are_received() {
        let mut palette = Palette::new();
        assert!(!palette.is_complete());

        for index in 0..16 {
            assert!(
                !palette.handle_osc(&format!("4;{index};rgb:{index:02x}/00/00"), false),
                "completed early at index {index}"
            );
        }
        assert!(!palette.handle_osc("10;rgb:ff/ff/ff", false));
        assert!(palette.handle_osc("11;rgb:00/00/00", false));

        assert!(palette.is_complete());
        let colors = palette.colors();
        assert_eq!(colors[5].to_rgba(), color(5 << 16).to_rgba());
        assert_eq!(colors[IndexedColor::Foreground as usize].to_rgba(), color(0xffffff).to_rgba());
        assert_eq!(colors[IndexedColor::Background as usize].to_rgba(), color(0x000000).to_rgba());
    }

    #[test]
    fn assembles_partial_osc_replies() {
        let mut palette = Palette::new();
        assert!(!palette.handle_osc("4;7;rgb:ab", true));
        assert!(!palette.handle_osc("/cd/ef", true));
        assert!(!palette.handle_osc("", false));
        assert_eq!(palette.colors()[7].to_rgba(), color(0xabcdef).to_rgba());
    }

    #[test]
    fn reset_clears_collected_colors() {
        let mut palette = Palette::new();
        for index in 0..16 {
            palette.handle_osc(&format!("4;{index};rgb:ff/00/00"), false);
        }
        palette.handle_osc("10;rgb:ff/ff/ff", false);
        assert!(!palette.is_complete());

        palette.reset();
        assert!(!palette.is_complete());
        assert_eq!(palette.colors()[0].to_rgba(), DEFAULT_THEME[0].to_rgba());
        assert!(!palette.handle_osc("11;rgb:00/00/00", false));
        assert!(!palette.is_complete());
    }
}
