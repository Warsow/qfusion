//! Font asset selection, text measurement/layout, Quake color tokens, and a 1024-pixel atlas.
//!
//! [`crate::canvas::font::FontSystem`] lazily loads font files through [`qf_content::assets::AssetManager`],
//! rasterizes glyph outlines into a CPU RGBA atlas, and lays text out in top-left
//! canvas coordinates.  Text can be color-token parsed or rendered with one
//! base color.  Missing requested fonts fall back to the asset manager's fallback
//! font path when that file is available.

#![allow(
    dead_code,
    clippy::too_many_arguments,
    clippy::question_mark,
    clippy::collapsible_if,
    clippy::chunks_exact_to_as_chunks
)]

use std::collections::HashMap;

use ab_glyph::{Font, FontArc, GlyphId, PxScale, ScaleFont};
use qf_content::assets::AssetManager;

use super::{FontSpec, FontStyle, HudAlign};

const ATLAS_SIZE: usize = 1024;

/// A borrowed source-text slice with the color active for that slice.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct ColorSpan<'a> {
    /// Slice of the original source text or the literal `^` emitted by `^^`.
    pub text: &'a str,
    /// RGBA color active for this slice.
    pub color: [f32; 4],
}

/// Converts a Quake-style color digit to RGBA.
///
/// Digits `0` through `7` select black, red, green, yellow, blue, cyan,
/// magenta, and white respectively; `8` is orange and digits `9` or greater
/// are gray.
pub fn quake_color(digit: u8) -> [f32; 4] {
    let rgb = match digit {
        0 => [0.0, 0.0, 0.0],
        1 => [1.0, 0.0, 0.0],
        2 => [0.0, 1.0, 0.0],
        3 => [1.0, 1.0, 0.0],
        4 => [0.0, 0.0, 1.0],
        5 => [0.0, 1.0, 1.0],
        6 => [1.0, 0.0, 1.0],
        7 => [1.0, 1.0, 1.0],
        8 => [1.0, 0.5, 0.0],
        _ => [0.5, 0.5, 0.5],
    };
    [rgb[0], rgb[1], rgb[2], 1.0]
}

/// Parses Quake `^digit` and `^^` sequences into borrowed text spans.
///
/// `^0` through `^9` change the active color for following text.  `^^` emits
/// a literal caret.  Unknown two-character sequences preserve the caret as
/// ordinary text.  The function does not allocate or copy source text slices
/// beyond the returned `String`-free spans.
pub fn parse_color_tokens(text: &str) -> Vec<ColorSpan<'_>> {
    let mut result = Vec::new();
    let mut color = [1.0; 4];
    let bytes = text.as_bytes();
    let mut start = 0;
    let mut i = 0;
    while i + 1 < bytes.len() {
        if bytes[i] != b'^' {
            i += 1;
            continue;
        }
        let next = bytes[i + 1];
        if i > start {
            result.push(ColorSpan {
                text: &text[start..i],
                color,
            });
        }
        if next == b'^' {
            result.push(ColorSpan { text: "^", color });
            i += 2;
            start = i;
        } else if next.is_ascii_digit() {
            color = quake_color(next - b'0');
            i += 2;
            start = i;
        } else {
            result.push(ColorSpan {
                text: &text[i..i + 1],
                color,
            });
            i += 1;
            start = i;
        }
    }
    if start < text.len() {
        result.push(ColorSpan {
            text: &text[start..],
            color,
        });
    }
    result
}

/// Removes Quake color tokens and returns visible text.
///
/// `^^` becomes one literal caret.  This is useful for sizing or plain-text
/// consumers that do not need span colors.
///
/// # Example
/// ```
/// use qf_render::canvas::font::strip_color_tokens;
/// assert_eq!(strip_color_tokens("^1Red ^7White ^^literal"), "Red White ^literal");
/// ```
pub fn strip_color_tokens(text: &str) -> String {
    parse_color_tokens(text).iter().map(|s| s.text).collect()
}

/// Cached placement of one glyph inside the CPU font atlas.
#[derive(Clone, Copy, Debug)]
pub struct AtlasGlyph {
    /// Normalized atlas rectangle `[u0,v0,u1,v1]`.
    pub uv: [f32; 4],
    /// Horizontal offset of the outline's minimum x in atlas-glyph local pixels.
    pub x: f32,
    /// Vertical offset of the outline's minimum y in atlas-glyph local pixels.
    pub y: f32,
    /// Rasterized outline width in pixels.
    pub w: f32,
    /// Rasterized outline height in pixels.
    pub h: f32,
}

/// One placed character in a final text layout.
#[derive(Clone, Debug)]
pub struct LayoutGlyph {
    /// Source character.
    pub ch: char,
    /// Left edge in top-left screen coordinates.
    pub x: f32,
    /// Top edge in top-left screen coordinates.
    pub y: f32,
    /// Width of the rasterized glyph.
    pub w: f32,
    /// Height of the rasterized glyph.
    pub h: f32,
    /// Normalized atlas rectangle.
    pub uv: [f32; 4],
    /// RGBA color for this character.
    pub color: [f32; 4],
}

/// Wrapped and aligned output of [`crate::canvas::font::FontSystem::layout`].
#[derive(Clone, Debug, Default)]
pub struct TextLayout {
    /// Individual glyph placements and per-glyph colors.
    pub glyphs: Vec<LayoutGlyph>,
    /// Maximum rendered line width.
    pub width: f32,
    /// Total layout block height.
    pub height: f32,
    /// Number of wrapped lines.
    pub lines: usize,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash)]
struct FontKey {
    path: &'static str,
    size: u32,
    glyph: GlyphId,
}

/// Lazy font loader, 1024-pixel RGBA atlas, and text layout cache owner.
///
/// Font data and glyph placements are mutated as text is measured and laid out.
/// The atlas is shared by a renderer and can be uploaded with
/// [`crate::canvas::font::FontSystem::upload`] after `take_dirty` becomes true.
pub struct FontSystem {
    fonts: HashMap<String, Option<FontArc>>,
    pixels: Vec<u8>,
    placements: HashMap<FontKey, AtlasGlyph>,
    x: usize,
    y: usize,
    row_h: usize,
    dirty: bool,
}

/// Creates a font system through [`crate::canvas::font::FontSystem::new`].
impl Default for FontSystem {
    fn default() -> Self {
        Self::new()
    }
}

impl FontSystem {
    /// Creates an empty cache with a 1024x1024 RGBA CPU atlas.
    ///
    /// No font assets are read at construction; font files are loaded on the
    /// first availability, measure, or layout request.
    pub fn new() -> Self {
        Self {
            fonts: HashMap::new(),
            pixels: vec![0; ATLAS_SIZE * ATLAS_SIZE * 4],
            placements: HashMap::new(),
            x: 0,
            y: 0,
            row_h: 0,
            dirty: true,
        }
    }

    /// Returns the CPU and GPU atlas dimensions, currently `(1024, 1024)`.
    pub fn dimensions(&self) -> (u32, u32) {
        (ATLAS_SIZE as u32, ATLAS_SIZE as u32)
    }
    /// Returns the row-major RGBA8 atlas bytes.
    ///
    /// Rasterized glyph pixels use white RGB and coverage in alpha; unwritten
    /// pixels remain zero.  The slice length is `1024 * 1024 * 4`.
    pub fn pixels(&self) -> &[u8] {
        &self.pixels
    }
    /// Returns whether the atlas changed and clears the dirty flag.
    ///
    /// This uses a read-and-clear operation.  A first call after new glyph
    /// rasterization returns `true`; a subsequent call before another change
    /// returns `false`.
    pub fn take_dirty(&mut self) -> bool {
        std::mem::take(&mut self.dirty)
    }

    /// Reports whether `spec` resolves to a loadable font or fallback font.
    ///
    /// This caches missing and present font results by resolved family path.
    /// Font availability does not guarantee that every glyph outline exists.
    pub fn font_available(&mut self, assets: &AssetManager, spec: &FontSpec) -> bool {
        self.font(assets, spec).is_some()
    }

    fn font(&mut self, assets: &AssetManager, spec: &FontSpec) -> Option<FontArc> {
        let path = font_path(&spec.family, spec.style);
        self.fonts
            .entry(path.to_string())
            .or_insert_with(|| {
                assets
                    .read(path)
                    .ok()
                    .and_then(|b| FontArc::try_from_vec(b).ok())
                    .or_else(|| {
                        assets
                            .read("fonts/fallback/DroidSansFallback.ttf")
                            .ok()
                            .and_then(|b| FontArc::try_from_vec(b).ok())
                    })
            })
            .clone()
    }

    /// Measures one line with font kerning and horizontal advances.
    ///
    /// Returns `0.0` if the requested family/fallback font cannot be loaded.
    /// Color-token syntax is not interpreted or stripped by this method.
    pub fn measure(&mut self, assets: &AssetManager, spec: &FontSpec, text: &str) -> f32 {
        let Some(font) = self.font(assets, spec) else {
            return 0.0;
        };
        measure_line(&font, spec.size_px, text)
    }

    /// Wraps and lays out text, rasterizing missing glyphs into the atlas.
    ///
    /// `pos` is the alignment anchor and `align` determines horizontal/vertical
    /// placement.  When `parse_colors` is true, Quake `^digit` and `^^` spans
    /// supply per-glyph colors; otherwise `base_color` is used.  `max_width`
    /// enables word wrapping at spaces and explicit newline splitting.
    ///
    /// Returns `None` if the requested family and fallback font cannot be
    /// loaded.  Otherwise it returns glyph positions, maximum line width, total
    /// block height, and line count.
    pub fn layout(
        &mut self,
        assets: &AssetManager,
        spec: &FontSpec,
        align: HudAlign,
        pos: [f32; 2],
        base_color: [f32; 4],
        parse_colors: bool,
        max_width: Option<f32>,
        text: &str,
    ) -> Option<TextLayout> {
        let Some(font) = self.font(assets, spec) else {
            return None;
        };
        let chunks: Vec<_> = if parse_colors {
            parse_color_tokens(text)
        } else {
            vec![ColorSpan {
                text,
                color: base_color,
            }]
        }
        .into_iter()
        .map(|span| (span.text.to_string(), span.color))
        .collect();
        let joined: String = chunks.iter().map(|(s, _)| s.as_str()).collect();
        let lines = wrap_text(&font, spec.size_px, &joined, max_width);
        let line_height = spec.size_px.max(1.0) * 1.2;
        let total_h = line_height * lines.len() as f32;
        let mut layout = TextLayout {
            lines: lines.len(),
            height: total_h,
            width: 0.0,
            ..Default::default()
        };
        let top = align.vertical_align(pos[1], total_h);
        // Color tokens do not survive wrapping into a global offset, so walk the source chunks
        // and consume characters from the wrapped lines.
        let stream: Vec<(char, [f32; 4])> = chunks
            .iter()
            .flat_map(|(s, c)| s.chars().map(move |ch| (ch, *c)))
            .collect();
        let mut stream_index = 0;
        for (line_index, line) in lines.iter().enumerate() {
            let width = measure_line(&font, spec.size_px, line);
            layout.width = layout.width.max(width);
            let mut x = align.horizontal_align(pos[0], width);
            let baseline = top + line_index as f32 * line_height + spec.size_px;
            let mut previous = None;
            for ch in line.chars() {
                while stream_index < stream.len()
                    && stream[stream_index].0.is_whitespace()
                    && !ch.is_whitespace()
                {
                    stream_index += 1;
                }
                let color = stream.get(stream_index).map(|v| v.1).unwrap_or(base_color);
                if stream_index < stream.len() {
                    stream_index += 1;
                }
                let scaled = font.as_scaled(PxScale::from(spec.size_px));
                if let Some(prev) = previous {
                    x += scaled.kern(prev, font.glyph_id(ch));
                }
                let id = font.glyph_id(ch);
                if !ch.is_whitespace() {
                    if let Some(g) =
                        self.rasterize(&font, id, spec.size_px, font_path(&spec.family, spec.style))
                    {
                        layout.glyphs.push(LayoutGlyph {
                            ch,
                            x: x + g.x,
                            y: baseline + g.y,
                            w: g.w,
                            h: g.h,
                            uv: g.uv,
                            color,
                        });
                    }
                }
                x += scaled.h_advance(id);
                previous = Some(id);
            }
        }
        Some(layout)
    }

    fn rasterize(
        &mut self,
        font: &FontArc,
        id: GlyphId,
        size: f32,
        path: &'static str,
    ) -> Option<AtlasGlyph> {
        let key = FontKey {
            path,
            size: size.to_bits(),
            glyph: id,
        };
        if let Some(glyph) = self.placements.get(&key) {
            return Some(*glyph);
        }
        let glyph = id.with_scale_and_position(PxScale::from(size), ab_glyph::point(0.0, 0.0));
        let outline = font.outline_glyph(glyph)?;
        let bounds = outline.px_bounds();
        let w = (bounds.max.x - bounds.min.x).ceil().max(1.0) as usize;
        let h = (bounds.max.y - bounds.min.y).ceil().max(1.0) as usize;
        if self.x + w + 1 > ATLAS_SIZE {
            self.x = 0;
            self.y += self.row_h + 1;
            self.row_h = 0;
        }
        if self.y + h + 1 > ATLAS_SIZE {
            self.placements.clear();
            self.pixels.fill(0);
            self.x = 0;
            self.y = 0;
            self.row_h = 0;
            self.dirty = true;
        }
        let (x, y) = (self.x, self.y);
        outline.draw(|px, py, coverage| {
            let offset = ((y + py as usize) * ATLAS_SIZE + x + px as usize) * 4;
            self.pixels[offset..offset + 4].copy_from_slice(&[
                255,
                255,
                255,
                (coverage * 255.0) as u8,
            ]);
        });
        self.x += w + 1;
        self.row_h = self.row_h.max(h);
        let result = AtlasGlyph {
            uv: [
                x as f32 / ATLAS_SIZE as f32,
                y as f32 / ATLAS_SIZE as f32,
                (x + w) as f32 / ATLAS_SIZE as f32,
                (y + h) as f32 / ATLAS_SIZE as f32,
            ],
            x: bounds.min.x,
            y: bounds.min.y,
            w: w as f32,
            h: h as f32,
        };
        self.placements.insert(key, result);
        self.dirty = true;
        Some(result)
    }

    /// Uploads the current 1024x1024 RGBA atlas if it is dirty.
    ///
    /// `texture` is expected to be a matching 1024x1024 RGBA texture.  The
    /// method clears the dirty flag by calling [`crate::canvas::font::FontSystem::take_dirty`] and
    /// returns `true` only when `queue.write_texture` work was requested.
    pub fn upload(&mut self, queue: &wgpu::Queue, texture: &wgpu::Texture) -> bool {
        if !self.take_dirty() {
            return false;
        }
        queue.write_texture(
            wgpu::TexelCopyTextureInfo {
                texture,
                mip_level: 0,
                origin: wgpu::Origin3d::ZERO,
                aspect: wgpu::TextureAspect::All,
            },
            &self.pixels,
            wgpu::TexelCopyBufferLayout {
                offset: 0,
                bytes_per_row: Some((ATLAS_SIZE * 4) as u32),
                rows_per_image: Some(ATLAS_SIZE as u32),
            },
            wgpu::Extent3d {
                width: ATLAS_SIZE as u32,
                height: ATLAS_SIZE as u32,
                depth_or_array_layers: 1,
            },
        );
        true
    }
}

fn measure_line(font: &FontArc, size: f32, text: &str) -> f32 {
    let scaled = font.as_scaled(PxScale::from(size));
    let mut width = 0.0;
    let mut prev = None;
    for ch in text.chars() {
        let id = font.glyph_id(ch);
        if let Some(previous) = prev {
            width += scaled.kern(previous, id);
        }
        width += scaled.h_advance(id);
        prev = Some(id);
    }
    width
}

fn wrap_text(font: &FontArc, size: f32, text: &str, max_width: Option<f32>) -> Vec<String> {
    let Some(max) = max_width else {
        return text.split('\n').map(str::to_string).collect();
    };
    let font = font.clone();
    let mut lines = Vec::new();
    for paragraph in text.split('\n') {
        let mut line = String::new();
        for word in paragraph.split(' ') {
            let candidate = if line.is_empty() {
                word.to_string()
            } else {
                format!("{line} {word}")
            };
            if !line.is_empty() && measure_line(&font, size, &candidate) > max {
                lines.push(line);
                line = word.to_string();
            } else {
                line = candidate;
            }
        }
        lines.push(line);
    }
    lines
}
/// Resolves an engine font family and style to an asset path.
///
/// Matching is ASCII-case-insensitive and recognizes known Warsow family names.
/// Bold families use the bold asset when available; unknown families resolve
/// to the fallback font path.
pub fn font_path(family: &str, style: FontStyle) -> &'static str {
    let family = family.to_ascii_lowercase();
    match (family.as_str(), style) {
        ("con_fontsystemmono" | "droid sans mono", _) => "fonts/DroidSansMono.ttf",
        ("virtue", _) => "fonts/Virtue.ttf",
        ("hemi head" | "hemihead", _) => "fonts/hemihead-bd-it.otf",
        ("silhouette", _) => "fonts/Silhouette.ttf",
        ("con_fontsystem" | "droid sans" | "", FontStyle::Bold | FontStyle::BoldItalic) => {
            "fonts/DroidSans-Bold.ttf"
        }
        ("con_fontsystem" | "droid sans" | "", _) => "fonts/DroidSans.ttf",
        _ => "fonts/fallback/DroidSansFallback.ttf",
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::PathBuf;

    #[test]
    fn strips_and_parses_quake_colors() {
        assert_eq!(
            strip_color_tokens("^1Red ^7White ^^literal"),
            "Red White ^literal"
        );
        let spans = parse_color_tokens("^1Red ^7White ^^literal");
        assert_eq!(spans[0].text, "Red ");
        assert_eq!(spans[0].color, [1.0, 0.0, 0.0, 1.0]);
        assert_eq!(spans[1].text, "White ");
        assert_eq!(spans[1].color, [1.0; 4]);
        assert_eq!(spans[2].text, "^");
    }

    #[test]
    fn real_pack_fonts_rasterize() {
        let dir: PathBuf = std::env::var("QF_BASEWSW")
            .or_else(|_| std::env::var("WARSOW_BASEWSW"))
            .unwrap_or_else(|_| r"C:\Program Files (x86)\Warsow 2.1\basewsw".into())
            .into();
        if !dir.is_dir() {
            eprintln!("skipped: {} not found", dir.display());
            return;
        }
        let mut assets = AssetManager::new();
        assets.mount_pk3_dir(&dir).unwrap();
        let cases = [
            ("virtue", FontStyle::Normal, "fonts/Virtue.ttf"),
            ("droid sans", FontStyle::Normal, "fonts/DroidSans.ttf"),
            ("droid sans", FontStyle::Bold, "fonts/DroidSans-Bold.ttf"),
            ("hemi head", FontStyle::Italic, "fonts/hemihead-bd-it.otf"),
        ];
        let mut system = FontSystem::new();
        for (family, style, expected) in cases {
            assert_eq!(font_path(family, style), expected);
            let spec = FontSpec {
                family: family.into(),
                style,
                size_px: 32.0,
            };
            assert!(system.font_available(&assets, &spec));
            let layout = system
                .layout(
                    &assets,
                    &spec,
                    HudAlign::default(),
                    [0.0, 0.0],
                    [1.0; 4],
                    false,
                    None,
                    "Aa09",
                )
                .unwrap();
            assert!(!layout.glyphs.is_empty());
        }
        assert!(system.pixels().chunks_exact(4).any(|p| p[3] != 0));
    }
}
