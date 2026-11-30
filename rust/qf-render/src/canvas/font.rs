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

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct ColorSpan<'a> {
    pub text: &'a str,
    pub color: [f32; 4],
}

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

pub fn strip_color_tokens(text: &str) -> String {
    parse_color_tokens(text).iter().map(|s| s.text).collect()
}

#[derive(Clone, Copy, Debug)]
pub struct AtlasGlyph {
    pub uv: [f32; 4],
    pub x: f32,
    pub y: f32,
    pub w: f32,
    pub h: f32,
}

#[derive(Clone, Debug)]
pub struct LayoutGlyph {
    pub ch: char,
    pub x: f32,
    pub y: f32,
    pub w: f32,
    pub h: f32,
    pub uv: [f32; 4],
    pub color: [f32; 4],
}

#[derive(Clone, Debug, Default)]
pub struct TextLayout {
    pub glyphs: Vec<LayoutGlyph>,
    pub width: f32,
    pub height: f32,
    pub lines: usize,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash)]
struct FontKey {
    path: &'static str,
    size: u32,
    glyph: GlyphId,
}

pub struct FontSystem {
    fonts: HashMap<String, Option<FontArc>>,
    pixels: Vec<u8>,
    placements: HashMap<FontKey, AtlasGlyph>,
    x: usize,
    y: usize,
    row_h: usize,
    dirty: bool,
}

impl Default for FontSystem {
    fn default() -> Self {
        Self::new()
    }
}

impl FontSystem {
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

    pub fn dimensions(&self) -> (u32, u32) {
        (ATLAS_SIZE as u32, ATLAS_SIZE as u32)
    }
    pub fn pixels(&self) -> &[u8] {
        &self.pixels
    }
    pub fn take_dirty(&mut self) -> bool {
        std::mem::take(&mut self.dirty)
    }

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

    pub fn measure(&mut self, assets: &AssetManager, spec: &FontSpec, text: &str) -> f32 {
        let Some(font) = self.font(assets, spec) else {
            return 0.0;
        };
        measure_line(&font, spec.size_px, text)
    }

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
