//! MD3 model parser (`IDP3`, version 15). Headless: no GPU types.
//!
//! The parser reads fixed-width little-endian model headers and produces CPU
//! frames, tags, surfaces, triangles, UVs, positions, normals, and shader names.
//! It validates the identifier, version, frame count, and triangle indices. A
//! successful model retains the file's MD3 coordinates and frame-major data
//! layout; callers or their renderers may perform any coordinate conversion.
//!
//! # Example
//! ```rust
//! use qf_content::md3::{Md3Error, parse};
//! assert_eq!(parse(b"xxxx").unwrap_err(), Md3Error::BadIdent);
//! ```

use std::fmt;

use qf_math::{Mat3, Vec3};

const IDENT: &[u8; 4] = b"IDP3";
const VERSION: i32 = 15;
const HEADER_LEN: usize = 108;
const FRAME_LEN: usize = 56;
const TAG_LEN: usize = 112;
const SURFACE_HEADER_LEN: usize = 108;
const XYZ_SCALE: f32 = 1.0 / 64.0;

/// Parse failure for an MD3 `IDP3` model.
#[derive(Debug, Clone, PartialEq)]
pub enum Md3Error {
    /// The 4-byte file identifier is not `IDP3`.
    BadIdent,
    /// The header reports an MD3 version other than 15.
    BadVersion(i32),
    /// A fixed header/table field requires bytes that are absent. The payload
    /// names the structure being read.
    Truncated(&'static str),
    /// A negative or otherwise invalid count was encountered. The payload names
    /// the count.
    BadCount(&'static str),
    /// A triangle vertex index is outside the surface vertex array.
    BadIndex,
}

impl fmt::Display for Md3Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Md3Error::BadIdent => write!(f, "not an IDP3 model"),
            Md3Error::BadVersion(v) => write!(f, "unsupported md3 version {v}"),
            Md3Error::Truncated(w) => write!(f, "md3 truncated while reading {w}"),
            Md3Error::BadCount(w) => write!(f, "md3 has an invalid {w} count"),
            Md3Error::BadIndex => write!(f, "md3 triangle index out of range"),
        }
    }
}

impl std::error::Error for Md3Error {}

/// One animation frame's world-space bounds, origin, radius, and name.
#[derive(Debug, Clone, PartialEq)]
pub struct Md3Frame {
    /// Minimum corner of the frame's bounding box.
    pub mins: Vec3,
    /// Maximum corner of the frame's bounding box.
    pub maxs: Vec3,
    /// Translation origin stored in the frame.
    pub origin: Vec3,
    /// Bounding-sphere radius stored in the frame.
    pub radius: f32,
    /// 16-byte NUL-padded frame name converted to a Rust string.
    pub name: String,
}

/// One named attachment point and orientation in an MD3 frame.
///
/// `axis` rows are the MD3 forward, left, and up vectors, in that order.
#[derive(Debug, Clone, PartialEq)]
pub struct Md3Tag {
    /// Tag name from the fixed 64-byte MD3 field.
    pub name: String,
    /// Tag origin in the frame.
    pub origin: Vec3,
    /// Three-row orientation matrix.
    pub axis: Mat3,
}

/// CPU geometry and material data for one MD3 surface.
#[derive(Debug, Clone, PartialEq)]
pub struct Md3Surface {
    /// Surface name.
    pub name: String,
    /// Shader names referenced by the surface.
    pub shaders: Vec<String>,
    /// Vertex-index triangles.
    pub triangles: Vec<[u32; 3]>,
    /// Per-vertex texture coordinates.
    pub uvs: Vec<[f32; 2]>,
    /// Per-frame positions. Storage is frame-major: `frame * num_verts`
    /// through `(frame + 1) * num_verts`.
    pub positions: Vec<Vec3>,
    /// Per-frame normals with the same frame-major layout as [`Md3Surface::positions`].
    pub normals: Vec<Vec3>,
    /// Number of vertices per frame.
    pub num_verts: usize,
}

impl Md3Surface {
    /// Returns the position slice for one zero-based frame.
    ///
    /// The surface stores `num_verts` positions per frame.
    ///
    /// # Panics
    /// Panics if `frame` would extend beyond `positions` or if public fields
    /// leave an inconsistent range.
    pub fn frame_positions(&self, frame: usize) -> &[Vec3] {
        &self.positions[frame * self.num_verts..(frame + 1) * self.num_verts]
    }

    /// Returns the normal slice for one zero-based frame.
    ///
    /// The surface stores `num_verts` normals per frame.
    ///
    /// # Panics
    /// Panics if `frame` would extend beyond `normals` or if public fields
    /// leave an inconsistent range.
    pub fn frame_normals(&self, frame: usize) -> &[Vec3] {
        &self.normals[frame * self.num_verts..(frame + 1) * self.num_verts]
    }
}

/// Parsed CPU representation of a complete MD3 model.
///
/// The model owns all decoded strings and vectors. It has no GPU resource or
/// texture state.
#[derive(Debug, Clone, PartialEq)]
pub struct Md3Model {
    /// Model name from the fixed 64-byte header field.
    pub name: String,
    /// Frames in file order.
    pub frames: Vec<Md3Frame>,
    /// Tags in frame-major storage: `frames * num_tags` entries.
    pub tags: Vec<Md3Tag>,
    /// Number of tag entries stored in each frame.
    pub num_tags: usize,
    /// Surfaces in file order.
    pub surfaces: Vec<Md3Surface>,
}

impl Md3Model {
    /// Returns tags for one zero-based frame.
    ///
    /// # Panics
    /// Panics if `frame` would extend beyond [`Md3Model::tags`] or if the public
    /// fields leave an inconsistent range.
    pub fn frame_tags(&self, frame: usize) -> &[Md3Tag] {
        &self.tags[frame * self.num_tags..(frame + 1) * self.num_tags]
    }

    /// Finds a tag in a frame by case-insensitive name.
    ///
    /// Returns `None` when no tag name matches. Callers should pass a frame
    /// index in `0..frames.len()`; an invalid public range may panic through
    /// [`Md3Model::frame_tags`].
    pub fn tag(&self, frame: usize, name: &str) -> Option<&Md3Tag> {
        self.frame_tags(frame)
            .iter()
            .find(|t| t.name.eq_ignore_ascii_case(name))
    }
}

struct Reader<'a>(&'a [u8]);

impl Reader<'_> {
    fn slice(&self, ofs: usize, len: usize, what: &'static str) -> Result<&[u8], Md3Error> {
        ofs.checked_add(len)
            .and_then(|end| self.0.get(ofs..end))
            .ok_or(Md3Error::Truncated(what))
    }

    fn i32(&self, ofs: usize, what: &'static str) -> Result<i32, Md3Error> {
        let b = self.slice(ofs, 4, what)?;
        Ok(i32::from_le_bytes([b[0], b[1], b[2], b[3]]))
    }

    fn count(&self, ofs: usize, what: &'static str) -> Result<usize, Md3Error> {
        usize::try_from(self.i32(ofs, what)?).map_err(|_| Md3Error::BadCount(what))
    }

    fn f32(&self, ofs: usize, what: &'static str) -> Result<f32, Md3Error> {
        Ok(f32::from_bits(self.i32(ofs, what)? as u32))
    }

    fn vec3(&self, ofs: usize, what: &'static str) -> Result<Vec3, Md3Error> {
        Ok(Vec3::new(
            self.f32(ofs, what)?,
            self.f32(ofs + 4, what)?,
            self.f32(ofs + 8, what)?,
        ))
    }

    fn string(&self, ofs: usize, len: usize, what: &'static str) -> Result<String, Md3Error> {
        let b = self.slice(ofs, len, what)?;
        let end = b.iter().position(|&c| c == 0).unwrap_or(len);
        Ok(String::from_utf8_lossy(&b[..end]).into_owned())
    }
}

fn decode_normal(packed: u16) -> Vec3 {
    let scale = std::f32::consts::TAU / 255.0;
    let lat = f32::from((packed >> 8) as u8) * scale;
    let lng = f32::from((packed & 0xff) as u8) * scale;
    Vec3::new(lat.cos() * lng.sin(), lat.sin() * lng.sin(), lng.cos())
}

/// Parses a little-endian MD3 `IDP3`, version 15 model.
///
/// The parser reads fixed header/frame/tag/surface layouts, converts signed
/// 16-bit vertex coordinates with 1/64 scaling, swaps MD3 `(x, z, y)` vertex
/// components to this crate's `Vec3::new(x, y, z)` layout, and decodes packed
/// latitude/longitude normals. All positions and normals are frame-major and
/// all returned strings are NUL-terminated or lossily decoded where needed.
///
/// The returned [`Md3Model`] owns the decoded CPU data. It does not upload
/// textures or generate GPU resources. At least one frame is required.
///
/// # Errors
/// Returns [`Md3Error::BadIdent`] for an invalid identifier,
/// [`Md3Error::BadVersion`] for another version,
/// [`Md3Error::Truncated`] for absent fixed data,
/// [`Md3Error::BadCount`] for invalid frame/count/offset values, and
/// [`Md3Error::BadIndex`] for triangle indices outside a surface's vertex range.
pub fn parse(data: &[u8]) -> Result<Md3Model, Md3Error> {
    profiling::scope!("md3::parse");
    tracing::debug!(bytes = data.len(), "parsing MD3");
    let r = Reader(data);
    if r.slice(0, 4, "header")? != IDENT {
        return Err(Md3Error::BadIdent);
    }
    let version = r.i32(4, "header")?;
    if version != VERSION {
        return Err(Md3Error::BadVersion(version));
    }
    r.slice(0, HEADER_LEN, "header")?;
    let name = r.string(8, 64, "name")?;
    let num_frames = r.count(76, "frame")?;
    let num_tags = r.count(80, "tag")?;
    let num_surfaces = r.count(84, "surface")?;
    let ofs_frames = r.count(92, "frame offset")?;
    let ofs_tags = r.count(96, "tag offset")?;
    let ofs_surfaces = r.count(100, "surface offset")?;
    if num_frames == 0 {
        return Err(Md3Error::BadCount("frame"));
    }

    let mut frames = Vec::with_capacity(num_frames.min(4096));
    for i in 0..num_frames {
        let o = ofs_frames + i * FRAME_LEN;
        frames.push(Md3Frame {
            mins: r.vec3(o, "frame")?,
            maxs: r.vec3(o + 12, "frame")?,
            origin: r.vec3(o + 24, "frame")?,
            radius: r.f32(o + 36, "frame")?,
            name: r.string(o + 40, 16, "frame")?,
        });
    }

    let mut tags = Vec::new();
    for i in 0..num_frames * num_tags {
        let o = ofs_tags + i * TAG_LEN;
        let axis = Mat3::from_rows(
            r.vec3(o + 76, "tag")?,
            r.vec3(o + 88, "tag")?,
            r.vec3(o + 100, "tag")?,
        );
        tags.push(Md3Tag {
            name: r.string(o, 64, "tag")?,
            origin: r.vec3(o + 64, "tag")?,
            axis,
        });
    }

    let mut surfaces = Vec::with_capacity(num_surfaces.min(256));
    let mut so = ofs_surfaces;
    for _ in 0..num_surfaces {
        r.slice(so, SURFACE_HEADER_LEN, "surface")?;
        let sframes = r.count(so + 72, "surface frame")?;
        let num_shaders = r.count(so + 76, "shader")?;
        let num_verts = r.count(so + 80, "vertex")?;
        let num_tris = r.count(so + 84, "triangle")?;
        let ofs_tris = r.count(so + 88, "triangle offset")?;
        let ofs_shaders = r.count(so + 92, "shader offset")?;
        let ofs_st = r.count(so + 96, "st offset")?;
        let ofs_xyz = r.count(so + 100, "xyz offset")?;
        let ofs_end = r.count(so + 104, "surface end")?;

        let mut shaders = Vec::new();
        for i in 0..num_shaders {
            shaders.push(r.string(so + ofs_shaders + i * 68, 64, "shader")?);
        }
        let mut triangles = Vec::new();
        for i in 0..num_tris {
            let o = so + ofs_tris + i * 12;
            let mut t = [0u32; 3];
            for (k, v) in t.iter_mut().enumerate() {
                *v =
                    u32::try_from(r.i32(o + k * 4, "triangle")?).map_err(|_| Md3Error::BadIndex)?;
                if *v as usize >= num_verts {
                    return Err(Md3Error::BadIndex);
                }
            }
            triangles.push(t);
        }
        let mut uvs = Vec::new();
        for i in 0..num_verts {
            let o = so + ofs_st + i * 8;
            uvs.push([r.f32(o, "st")?, r.f32(o + 4, "st")?]);
        }
        let total = sframes * num_verts;
        let xyz = r.slice(so + ofs_xyz, total * 8, "vertices")?;
        let mut positions = Vec::with_capacity(total);
        let mut normals = Vec::with_capacity(total);
        for v in xyz.as_chunks::<8>().0 {
            let s = |i: usize| f32::from(i16::from_le_bytes([v[i], v[i + 1]])) * XYZ_SCALE;
            positions.push(Vec3::new(s(0), s(2), s(4)));
            normals.push(decode_normal(u16::from_le_bytes([v[6], v[7]])));
        }
        surfaces.push(Md3Surface {
            name: r.string(so + 4, 64, "surface name")?,
            shaders,
            triangles,
            uvs,
            positions,
            normals,
            num_verts,
        });
        if ofs_end == 0 {
            return Err(Md3Error::BadCount("surface end"));
        }
        so += ofs_end;
    }

    let model = Md3Model {
        name,
        frames,
        tags,
        num_tags,
        surfaces,
    };
    tracing::debug!(
        name = model.name,
        frames = model.frames.len(),
        tags = model.tags.len(),
        surfaces = model.surfaces.len(),
        "parsed MD3"
    );
    Ok(model)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn put(buf: &mut Vec<u8>, v: i32) {
        buf.extend_from_slice(&v.to_le_bytes());
    }

    fn fixed(buf: &mut Vec<u8>, s: &str, len: usize) {
        let mut b = s.as_bytes().to_vec();
        b.resize(len, 0);
        buf.extend(b);
    }

    fn sample() -> Vec<u8> {
        let mut b = Vec::new();
        b.extend_from_slice(IDENT);
        put(&mut b, VERSION);
        fixed(&mut b, "test", 64);
        put(&mut b, 0);
        put(&mut b, 1); // frames
        put(&mut b, 1); // tags
        put(&mut b, 1); // surfaces
        put(&mut b, 0);
        put(&mut b, 108); // frames
        put(&mut b, 108 + 56); // tags
        put(&mut b, 108 + 56 + 112); // surfaces
        put(&mut b, 0);
        for _ in 0..10 {
            put(&mut b, 0);
        }
        fixed(&mut b, "f0", 16);
        fixed(&mut b, "tag_x", 64);
        for v in [
            1.0f32, 2.0, 3.0, 1.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 1.0,
        ] {
            put(&mut b, v.to_bits() as i32);
        }
        let surf_start = b.len();
        b.extend_from_slice(IDENT);
        fixed(&mut b, "surf", 64);
        put(&mut b, 0);
        put(&mut b, 1);
        put(&mut b, 1); // shaders
        put(&mut b, 3); // verts
        put(&mut b, 1); // tris
        put(&mut b, 108); // tris
        put(&mut b, 108 + 12); // shaders
        put(&mut b, 108 + 12 + 68); // st
        put(&mut b, 108 + 12 + 68 + 24); // xyz
        put(&mut b, 108 + 12 + 68 + 24 + 24); // end
        for i in 0..3 {
            put(&mut b, i);
        }
        fixed(&mut b, "textures/x", 64);
        put(&mut b, 0);
        for _ in 0..6 {
            put(&mut b, 0x3f00_0000);
        }
        for i in 0..3i16 {
            for c in [64 * i, 0, 128, 0] {
                b.extend_from_slice(&c.to_le_bytes());
            }
        }
        assert_eq!(b.len() - surf_start, 108 + 12 + 68 + 24 + 24);
        b
    }

    #[test]
    fn parses_synthetic_model() {
        let m = parse(&sample()).unwrap();
        assert_eq!(m.name, "test");
        assert_eq!(m.frames.len(), 1);
        assert_eq!(m.tag(0, "TAG_X").unwrap().origin, Vec3::new(1.0, 2.0, 3.0));
        let s = &m.surfaces[0];
        assert_eq!(s.shaders, ["textures/x"]);
        assert_eq!(s.triangles, [[0, 1, 2]]);
        assert_eq!(s.frame_positions(0)[1], Vec3::new(1.0, 0.0, 2.0));
        assert_eq!(s.uvs[0], [0.5, 0.5]);
        let n = s.frame_normals(0)[0];
        assert!((n[0] * n[0] + n[1] * n[1] + n[2] * n[2] - 1.0).abs() < 1e-4);
    }

    #[test]
    fn rejects_bad_input() {
        assert_eq!(parse(b"XXXX"), Err(Md3Error::BadIdent));
        let mut d = sample();
        d[0] = b'X';
        assert_eq!(parse(&d), Err(Md3Error::BadIdent));
        let d = sample();
        assert!(parse(&d[..d.len() - 10]).is_err());
    }
}
