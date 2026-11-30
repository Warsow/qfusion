//! Baked light grid (`lightgrid` and `lightarray` lumps) used to light dynamic models.
//!
//! Follows `Mod_LoadLightgrid`, `Mod_LoadLightgrid_RBSP`, `Mod_LoadLightArray_RBSP`, and
//! `R_LightForOrigin` of the legacy renderer:
//! - `IBSP`: 8-byte `dgridlight_t` cells (ambient, diffuse, lat/long direction) with an
//!   identity index array; legacy copies diffuse into both ambient and diffuse on style 0.
//! - `FBSP`: 30-byte `rdgridlight_t` cells (4 styles of ambient + diffuse RGB, 4 style ids,
//!   lat/long direction) indexed by 16-bit `lightarray` entries.

use std::f32::consts::TAU;

use qf_math::Vec3;

const IBSP_CELL_SIZE: usize = 8;
const FBSP_CELL_SIZE: usize = 30;
const MAX_LIGHTMAPS: usize = 4;
const UNUSED_STYLE: u8 = 255;
const DEFAULT_GRID_SIZE: [f32; 3] = [64.0, 64.0, 128.0];

#[derive(Clone, Copy, Debug, PartialEq)]
struct Cell {
    ambient: [[u8; 3]; MAX_LIGHTMAPS],
    diffuse: [[u8; 3]; MAX_LIGHTMAPS],
    styles: [u8; MAX_LIGHTMAPS],
    direction: [u8; 2],
}

/// Light sampled at a point; colours are in 0..=1.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct GridLight {
    pub direction: Vec3,
    pub ambient: Vec3,
    pub diffuse: Vec3,
}

impl Default for GridLight {
    /// What the legacy renderer uses without a grid: a fixed direction, flat light.
    fn default() -> Self {
        Self {
            direction: Vec3::new(0.1, 0.2, 0.7).normalized_or(Vec3::Z),
            ambient: Vec3::splat(0.55),
            diffuse: Vec3::splat(0.45),
        }
    }
}

#[derive(Clone, Debug, Default)]
pub struct LightGrid {
    cells: Vec<Cell>,
    /// Optional `FBSP` `lightarray` indirection (`z * layer + y * row + x -> cell`).
    indices: Vec<u16>,
    size: [f32; 3],
    mins: [f32; 3],
    bounds: [i32; 3],
}

fn grid_extents(
    world_mins: [f32; 3],
    world_maxs: [f32; 3],
    grid_size: Option<[f32; 3]>,
) -> ([f32; 3], [f32; 3], [i32; 3]) {
    let size = match grid_size {
        Some(s) if s.iter().all(|&v| v >= 1.0) => s.map(|v| (v as i32) as f32),
        _ => DEFAULT_GRID_SIZE,
    };
    let mut mins = [0.0; 3];
    let mut bounds = [1; 3];
    for axis in 0..3 {
        // Legacy `Mod_LoadSubmodels` expands model 0 bounds by 1 unit and `Mod_Finish`
        // cancels that expansion with +1/-1, yielding exact `ceil`/`floor` on raw bounds.
        mins[axis] = size[axis] * (world_mins[axis] / size[axis]).ceil();
        let max = size[axis] * (world_maxs[axis] / size[axis]).floor();
        bounds[axis] = (((max - mins[axis]) / size[axis]) as i32).max(0) + 1;
    }
    (size, mins, bounds)
}

impl LightGrid {
    /// Decodes an `IBSP` 8-byte `lightgrid` lump (`world_mins`/`world_maxs` are model 0 bounds).
    pub fn parse(
        lump: &[u8],
        world_mins: [f32; 3],
        world_maxs: [f32; 3],
        grid_size: Option<[f32; 3]>,
    ) -> Self {
        let cells: Vec<Cell> = lump
            .as_chunks::<IBSP_CELL_SIZE>()
            .0
            .iter()
            .map(|c| {
                let rgb = [c[3], c[4], c[5]];
                Cell {
                    ambient: [rgb, [0; 3], [0; 3], [0; 3]],
                    diffuse: [rgb, [0; 3], [0; 3], [0; 3]],
                    styles: [0, UNUSED_STYLE, UNUSED_STYLE, UNUSED_STYLE],
                    direction: [c[6], c[7]],
                }
            })
            .collect();
        let (size, mins, bounds) = grid_extents(world_mins, world_maxs, grid_size);
        Self {
            cells,
            indices: Vec::new(),
            size,
            mins,
            bounds,
        }
    }

    /// Decodes an `FBSP` 30-byte `lightgrid` lump with its `u16` `lightarray` lump.
    pub fn parse_fbsp(
        lump: &[u8],
        light_array: &[u8],
        world_mins: [f32; 3],
        world_maxs: [f32; 3],
        grid_size: Option<[f32; 3]>,
    ) -> Self {
        let cells: Vec<Cell> = lump
            .as_chunks::<FBSP_CELL_SIZE>()
            .0
            .iter()
            .map(|c| Cell {
                ambient: std::array::from_fn(|k| [c[k * 3], c[k * 3 + 1], c[k * 3 + 2]]),
                diffuse: std::array::from_fn(|k| {
                    [c[12 + k * 3], c[12 + k * 3 + 1], c[12 + k * 3 + 2]]
                }),
                styles: [c[24], c[25], c[26], c[27]],
                direction: [c[28], c[29]],
            })
            .collect();
        let indices: Vec<u16> = light_array
            .as_chunks::<2>()
            .0
            .iter()
            .map(|&b| u16::from_le_bytes(b))
            .collect();
        let (size, mins, bounds) = grid_extents(world_mins, world_maxs, grid_size);
        Self {
            cells,
            indices,
            size,
            mins,
            bounds,
        }
    }

    pub fn is_empty(&self) -> bool {
        self.cells.is_empty()
    }

    /// Trilinear light at `origin` (`R_LightForOrigin` without dynamic lights).
    pub fn sample(&self, origin: Vec3) -> GridLight {
        if self.cells.is_empty() {
            return GridLight::default();
        }
        let mut base = [0i32; 3];
        let mut frac = [0.0f32; 3];
        for axis in 0..3 {
            let v = (origin[axis] - self.mins[axis]) / self.size[axis];
            let f = v.floor();
            base[axis] = f as i32;
            frac[axis] = v - f;
        }
        let row = self.bounds[0];
        let layer = self.bounds[0] * self.bounds[1];
        let first = base[2] * layer + base[1] * row + base[0];
        let last_cell = self.cells.len() as i32 - 1;
        let at = |index: i32| -> Cell {
            if self.indices.is_empty() {
                self.cells[index.clamp(0, last_cell) as usize]
            } else {
                let last_idx = self.indices.len() as i32 - 1;
                let cell = i32::from(self.indices[index.clamp(0, last_idx) as usize]);
                self.cells[cell.clamp(0, last_cell) as usize]
            }
        };
        let mut direction = [0.0; 3];
        let mut ambient = [0.0; 3];
        let mut diffuse = [0.0; 3];
        for corner in 0..8 {
            let (dx, dy, dz) = (corner & 1, (corner >> 1) & 1, corner >> 2);
            let weight = [(dx, 0), (dy, 1), (dz, 2)]
                .iter()
                .map(|&(hi, axis)| {
                    if hi == 1 {
                        frac[axis]
                    } else {
                        1.0 - frac[axis]
                    }
                })
                .product::<f32>();
            let cell = at(first + dx + dy * row + dz * layer);
            let d = lat_long_to_normal(cell.direction);
            for &style in &cell.styles {
                if style == UNUSED_STYLE {
                    break;
                }
                for i in 0..3 {
                    direction[i] += d[i] * weight;
                }
            }
            for k in 0..MAX_LIGHTMAPS {
                if cell.styles[k] != UNUSED_STYLE {
                    for i in 0..3 {
                        ambient[i] += f32::from(cell.ambient[k][i]) * weight;
                        diffuse[i] += f32::from(cell.diffuse[k][i]) * weight;
                    }
                }
            }
        }
        let scale = 1.0 / 255.0;
        let ambient = Vec3::from_array(clamp_color(ambient.map(|c| c * scale)));
        let diffuse = Vec3::from_array(clamp_color(diffuse.map(|c| c * scale)));
        GridLight {
            direction: Vec3::from_array(direction).normalized_or(Vec3::Z),
            ambient,
            diffuse,
        }
    }
}

/// `ColorNormalize`: scale down so the largest component is at most 1.
fn clamp_color(c: [f32; 3]) -> [f32; 3] {
    let max = c[0].max(c[1]).max(c[2]);
    if max > 1.0 { c.map(|v| v / max) } else { c }
}

/// `R_LatLongToNorm` with the legacy 256-entry sine table.
fn lat_long_to_normal(latlong: [u8; 2]) -> [f32; 3] {
    let sin = |i: u8| (f32::from(i) * TAU / 256.0).sin();
    let (a, b) = (latlong[0], latlong[1]);
    let (cos_a, sin_a) = (sin(a.wrapping_add(64)), sin(a));
    let (cos_b, sin_b) = (sin(b.wrapping_add(64)), sin(b));
    [cos_b * sin_a, sin_b * sin_a, cos_a]
}

#[cfg(test)]
mod tests {
    use super::*;

    fn ibsp_cell(color: [u8; 3], direction: [u8; 2]) -> [u8; 8] {
        [
            0,
            0,
            0,
            color[0],
            color[1],
            color[2],
            direction[0],
            direction[1],
        ]
    }

    fn fbsp_cell(ambient: [u8; 3], diffuse: [u8; 3], style0: u8, direction: [u8; 2]) -> [u8; 30] {
        let mut out = [0u8; 30];
        out[0..3].copy_from_slice(&ambient);
        out[12..15].copy_from_slice(&diffuse);
        out[24..28].copy_from_slice(&[style0, UNUSED_STYLE, UNUSED_STYLE, UNUSED_STYLE]);
        out[28..30].copy_from_slice(&direction);
        out
    }

    #[test]
    fn empty_grid_uses_default_light() {
        let grid = LightGrid::parse(&[], [0.0; 3], [64.0; 3], None);
        assert!(grid.is_empty());
        assert_eq!(grid.sample(Vec3::ONE), GridLight::default());
    }

    #[test]
    fn latlong_zero_points_up_and_quarter_turn_points_along_x_axis_pair() {
        let up = lat_long_to_normal([0, 0]);
        assert!((up[2] - 1.0).abs() < 1e-5);
        let side = lat_long_to_normal([64, 0]);
        assert!((side[0] - 1.0).abs() < 1e-5 && side[2].abs() < 1e-5);
    }

    #[test]
    fn interpolates_between_cells_and_clamps_outside() {
        // World spanning two cells along x: grid mins 64, bounds [2, 1, 1] with size 64.
        let mut lump = Vec::new();
        lump.extend(ibsp_cell([0, 0, 0], [0, 0]));
        lump.extend(ibsp_cell([200, 100, 0], [0, 0]));
        let grid = LightGrid::parse(
            &lump,
            [1.0, 1.0, 1.0],
            [180.0, 100.0, 130.0],
            Some([64.0, 64.0, 128.0]),
        );
        assert_eq!(grid.bounds, [2, 1, 1]);
        let mid = grid.sample(Vec3::new(96.0, 64.0, 128.0));
        assert!((mid.ambient[0] - 100.0 / 255.0).abs() < 1e-4);
        let far = grid.sample(Vec3::splat(5000.0));
        assert!(
            far.ambient
                .to_array()
                .iter()
                .all(|c| (0.0..=1.0).contains(c))
        );
    }

    #[test]
    fn fbsp_lightgrid_uses_30_byte_cells_lightarray_and_exact_bounds() {
        let mut lump = Vec::new();
        lump.extend(fbsp_cell([0, 0, 0], [0, 0, 0], UNUSED_STYLE, [0, 0]));
        lump.extend(fbsp_cell([60, 40, 20], [180, 120, 60], 0, [64, 0]));
        // Exact grid-aligned bounds [0..64, 0..64, 0..128] -> [2, 2, 2] = 8 array entries.
        let mut array = Vec::new();
        for _ in 0..8 {
            array.extend_from_slice(&1u16.to_le_bytes());
        }
        let grid = LightGrid::parse_fbsp(
            &lump,
            &array,
            [0.0, 0.0, 0.0],
            [64.0, 64.0, 128.0],
            Some([64.0, 64.0, 128.0]),
        );
        assert_eq!(grid.bounds, [2, 2, 2]);
        let sample = grid.sample(Vec3::new(32.0, 32.0, 64.0));
        assert!((sample.ambient[0] - 60.0 / 255.0).abs() < 1e-4);
        assert!((sample.diffuse[0] - 180.0 / 255.0).abs() < 1e-4);
        assert!((sample.direction[0] - 1.0).abs() < 1e-4);
    }
}
