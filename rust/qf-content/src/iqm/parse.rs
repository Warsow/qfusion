use std::collections::HashSet;

use super::*;

impl IqmModel {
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

pub fn parse(data: &[u8]) -> Result<IqmModel, IqmError> {
    parse_impl::parse(data)
}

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
