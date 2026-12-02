use std::collections::HashSet;

use super::*;

impl IqmModel {
    /// Finds a conventional standing-pose frame in this model.
    ///
    /// The lookup first accepts `legs_stand_idle` or `stand_idle`, case-insensitively.
    /// It then searches all animation names for a name containing both `"stand"` and
    /// `"idle"`.  A match's [`IqmAnimation::first_frame`](crate::iqm::IqmAnimation::first_frame) is returned, clamped to the
    /// last frame if the model has frames.  The fallback is frame zero.  This method does
    /// not read an external animation configuration file or interpolate between frames.
    ///
    /// # Examples
    ///
    /// ```
    /// use qf_content::iqm::{IqmAnimation, IqmModel};
    ///
    /// let model = IqmModel {
    ///     name: String::new(),
    ///     meshes: Vec::new(),
    ///     vertices: Vec::new(),
    ///     triangles: Vec::new(),
    ///     joints: Vec::new(),
    ///     poses: Vec::new(),
    ///     animations: vec![IqmAnimation {
    ///         name: "legs_stand_idle".into(),
    ///         first_frame: 12,
    ///         num_frames: 4,
    ///         framerate: 30.0,
    ///         flags: 0,
    ///     }],
    ///     frames: (0..20).map(|_| Vec::new()).collect(),
    ///     frame_channels: 0,
    ///     frame_bounds: Vec::new(),
    /// };
    ///
    /// assert_eq!(model.standing_frame(), 12);
    /// ```
    pub fn standing_frame(&self) -> usize {
        for anim in &self.animations {
            if anim.name.eq_ignore_ascii_case("legs_stand_idle")
                || anim.name.eq_ignore_ascii_case("stand_idle")
            {
                return usize::try_from(anim.first_frame)
                    .unwrap_or(0)
                    .min(self.frames.len().saturating_sub(1));
            }
        }
        for anim in &self.animations {
            let lower = anim.name.to_ascii_lowercase();
            if lower.contains("stand") && lower.contains("idle") {
                return usize::try_from(anim.first_frame)
                    .unwrap_or(0)
                    .min(self.frames.len().saturating_sub(1));
            }
        }
        0
    }
}

pub(super) struct Reader<'a> {
    data: &'a [u8],
}

impl<'a> Reader<'a> {
    pub(super) fn new(data: &'a [u8]) -> Self {
        Self { data }
    }

    pub(super) fn slice(
        &self,
        offset: usize,
        len: usize,
        what: &'static str,
    ) -> Result<&'a [u8], IqmError> {
        let end = offset.checked_add(len).ok_or(IqmError::BadOffset(what))?;
        self.data.get(offset..end).ok_or(IqmError::Truncated(what))
    }

    pub(super) fn table(
        &self,
        offset: usize,
        count: usize,
        element_size: usize,
        what: &'static str,
    ) -> Result<(), IqmError> {
        let byte_len = count
            .checked_mul(element_size)
            .ok_or(IqmError::BadSize(what))?;
        let end = offset
            .checked_add(byte_len)
            .ok_or(IqmError::BadOffset(what))?;
        if end > self.data.len() {
            return Err(IqmError::Truncated(what));
        }
        Ok(())
    }

    pub(super) fn u16(&self, offset: usize, what: &'static str) -> Result<u16, IqmError> {
        let bytes = self.slice(offset, 2, what)?;
        Ok(u16::from_le_bytes([bytes[0], bytes[1]]))
    }

    pub(super) fn u32(&self, offset: usize, what: &'static str) -> Result<u32, IqmError> {
        let bytes = self.slice(offset, 4, what)?;
        Ok(u32::from_le_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]))
    }

    pub(super) fn i32(&self, offset: usize, what: &'static str) -> Result<i32, IqmError> {
        Ok(self.u32(offset, what)? as i32)
    }

    pub(super) fn f32(&self, offset: usize, what: &'static str) -> Result<f32, IqmError> {
        let value = f32::from_bits(self.u32(offset, what)?);
        if value.is_finite() {
            Ok(value)
        } else {
            Err(IqmError::BadFloat(what))
        }
    }
}

pub(super) fn format_byte_size(format: u32) -> Option<usize> {
    match format {
        IQM_BYTE | IQM_UBYTE => Some(1),
        IQM_SHORT | IQM_USHORT | IQM_HALF => Some(2),
        IQM_INT | IQM_UINT | IQM_FLOAT => Some(4),
        IQM_DOUBLE => Some(8),
        _ => None,
    }
}

pub(super) fn text_at(text: &[u8], offset: u32, what: &'static str) -> Result<String, IqmError> {
    let offset = usize::try_from(offset).map_err(|_| IqmError::BadOffset(what))?;
    let remaining = text.get(offset..).ok_or(IqmError::BadOffset(what))?;
    let end = remaining
        .iter()
        .position(|byte| *byte == 0)
        .ok_or(IqmError::BadText(what))?;
    let text = std::str::from_utf8(&remaining[..end]).map_err(|_| IqmError::BadText(what))?;
    Ok(text.to_owned())
}

pub(super) fn validate_extensions(
    reader: &Reader<'_>,
    text: &[u8],
    expected: usize,
    mut offset: usize,
) -> Result<(), IqmError> {
    if expected == 0 {
        return if offset == 0 {
            Ok(())
        } else {
            Err(IqmError::BadCount("extension"))
        };
    }

    let mut visited = HashSet::with_capacity(expected);
    for _ in 0..expected {
        if offset == 0 || !visited.insert(offset) {
            return Err(IqmError::BadOffset("extension"));
        }
        reader.table(offset, 1, EXTENSION_LEN, "extension")?;
        text_at(
            text,
            reader.u32(offset, "extension name")?,
            "extension name",
        )?;
        let data_size = reader.u32(offset + 4, "extension data size")?;
        let data_offset = reader.u32(offset + 8, "extension data offset")?;
        if data_size > 0 && data_offset == 0 {
            return Err(IqmError::BadOffset("extension data"));
        }
        reader.table(
            data_offset as usize,
            data_size as usize,
            1,
            "extension data",
        )?;
        offset = reader.u32(offset + 12, "extension next offset")? as usize;
    }
    if offset != 0 {
        return Err(if visited.contains(&offset) {
            IqmError::BadOffset("extension")
        } else {
            IqmError::BadCount("extension")
        });
    }
    Ok(())
}

/// Parses a bounded IQM version 2 byte slice into a static model description.
///
/// `data` must begin with the `INTERQUAKEMODEL\0` identity and contain exactly
/// the number of bytes recorded in the IQM header's file-size field.  The implementation
/// validates the header, table offsets and sizes, shared text block, mesh ranges, triangle
/// indices, pose and joint hierarchies, frame channels and bounds, and linked extension
/// list before accepting the file.  It requires at least one mesh, three vertices, and one
/// triangle.
///
/// Position and texture-coordinate vertex arrays are mandatory and must use `float3` and
/// `float2` respectively.  Normal arrays are optional; if absent or too close to zero,
/// vertices receive `Vec3::Z`.  Blend arrays are also optional and default to
/// joint zero with a full first weight.  The implementation accepts blend indices encoded as
/// `IQM_BYTE`/`IQM_UBYTE` or `IQM_INT`/`IQM_UINT`; signed and unsigned short indices,
/// and other index formats, are unsupported.  Blend weights accept `IQM_UBYTE` or
/// `IQM_FLOAT`; negative float weights and weight sums at or below `1e-8` are rejected,
/// and accepted weights are normalized to sum to one.
///
/// Numbers are decoded little-endian.  Finite floating-point values are required for
/// positions, normals, pose and joint values, frames' bounds, and framerate.  Joint and
/// pose parent indexes must be `-1` or an earlier element, and each pose parent must match
/// its corresponding joint.  The parser does not interpret adjacency or comment tables.
///
/// Resource limits are intentionally small for content loading: text is at most 4 MiB,
/// and mesh, vertex-array, vertex, triangle, joint, animation, frame, and extension counts
/// have fixed maxima.  The exact limits are implementation details rather than an IQM
/// format guarantee, and [`IqmError`](crate::iqm::IqmError) describes a rejected file.
///
/// # Examples
///
/// ```
/// use qf_content::iqm::{IqmError, parse};
///
/// assert_eq!(parse(&[]), Err(IqmError::Truncated("header")));
/// ```
pub fn parse(data: &[u8]) -> Result<IqmModel, IqmError> {
    parse_impl::parse(data)
}

/// Reads a standing-frame index from a legacy Warsow animation configuration byte slice.
///
/// The input is limited to 1 MiB and must be UTF-8.  Blank lines and text after `//`
/// are ignored.  A non-empty line is considered when its first
/// whitespace-separated token's first character is an ASCII digit.  Every whitespace
/// separated token on that line is then parsed as a decimal `i64`.  The standing record
/// is at legacy animation index 6, with four values per record, so the implementation
/// reads collected value index `6 * 4`.
///
/// Each qualifying line contributes every whitespace-separated token.  Collection stops
/// after processing the line that makes the total exceed 28 values, so a particularly
/// long qualifying line is processed in full.  A negative standing value or a value that
/// cannot be stored as `usize` is returned as an invalid animation-config count.  This
/// function does not search an [`IqmModel::standing_frame`](crate::iqm::IqmModel::standing_frame) animation name;
/// callers choose whether to use the external configuration or the model's metadata.
///
/// # Errors
///
/// Returns [`IqmError::BadSize`](crate::iqm::IqmError::BadSize) if `data` exceeds the 1 MiB limit,
/// [`IqmError::BadText`](crate::iqm::IqmError::BadText) for invalid UTF-8 or a non-numeric token,
/// and [`IqmError::BadCount`](crate::iqm::IqmError::BadCount) if the standing value is absent or negative.
///
/// # Examples
///
/// ```
/// use qf_content::iqm::standing_frame_from_config;
///
/// let config = b"0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27\n";
/// let standing = standing_frame_from_config(config)?;
/// assert_eq!(standing, 24);
/// # Ok::<(), qf_content::iqm::IqmError>(())
/// ```
pub fn standing_frame_from_config(data: &[u8]) -> Result<usize, IqmError> {
    if data.len() > MAX_ANIMATION_CONFIG_BYTES {
        return Err(IqmError::BadSize("animation config"));
    }
    let text = std::str::from_utf8(data).map_err(|_| IqmError::BadText("animation config"))?;
    let mut animation_values = Vec::with_capacity((STANDING_ANIMATION_INDEX + 1) * 4);
    for raw_line in text.lines() {
        let line = raw_line.split("//").next().unwrap_or("").trim();
        let Some(first) = line.split_whitespace().next() else {
            continue;
        };
        if !first.as_bytes().first().is_some_and(u8::is_ascii_digit) {
            continue;
        }
        for token in line.split_whitespace() {
            let value = token
                .parse::<i64>()
                .map_err(|_| IqmError::BadText("animation config"))?;
            animation_values.push(value);
        }
        if animation_values.len() > (STANDING_ANIMATION_INDEX + 1) * 4 {
            break;
        }
    }
    let offset = STANDING_ANIMATION_INDEX * 4;
    let value = animation_values
        .get(offset)
        .ok_or(IqmError::BadCount("animation config"))?;
    usize::try_from(*value).map_err(|_| IqmError::BadCount("animation config"))
}
