#[derive(Debug, Clone, PartialEq)]
pub enum MapSource {
    /// `$lightmap`: the BSP lightmap of the surface.
    Lightmap,
    /// `$whiteimage`.
    White,
    Image(String),
    /// `animmap <fps> <frames...>`.
    Anim {
        fps: f32,
        frames: Vec<String>,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BlendFactor {
    Zero,
    One,
    SrcColor,
    OneMinusSrcColor,
    DstColor,
    OneMinusDstColor,
    SrcAlpha,
    OneMinusSrcAlpha,
    DstAlpha,
    OneMinusDstAlpha,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Blend {
    pub src: BlendFactor,
    pub dst: BlendFactor,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AlphaFunc {
    Gt0,
    Lt128,
    Ge128,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum WaveFunc {
    Sin,
    Triangle,
    Square,
    Sawtooth,
    InverseSawtooth,
    Noise,
    /// `wave distanceramp v0 v1 d0 d1`: `v0` up to distance `d0`, `v1` from `d1`, linear in
    /// between. The waveform fields hold `v0 v1 d0 d1` in `base amp phase freq` order.
    DistanceRamp,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Waveform {
    pub func: WaveFunc,
    pub base: f32,
    pub amp: f32,
    pub phase: f32,
    pub freq: f32,
}

impl Waveform {
    /// Distance ramp value at `distance` units from the viewer.
    pub fn distance_ramp(&self, distance: f32) -> f32 {
        let (v0, v1, d0, d1) = (self.base, self.amp, self.phase, self.freq);
        let t = if d1 > d0 {
            ((distance - d0) / (d1 - d0)).clamp(0.0, 1.0)
        } else if distance >= d1 {
            1.0
        } else {
            0.0
        };
        v0 + (v1 - v0) * t
    }

    /// Value of the waveform at `time` seconds. Distance ramps have no per-surface viewer
    /// distance on the CPU, so they evaluate at infinity (the far value).
    pub fn eval(&self, time: f32) -> f32 {
        if self.func == WaveFunc::DistanceRamp {
            return self.distance_ramp(f32::INFINITY);
        }
        let t = self.phase + time * self.freq;
        let f = t - t.floor();
        let v = match self.func {
            WaveFunc::Sin => (f * std::f32::consts::TAU).sin(),
            WaveFunc::Triangle => {
                if f < 0.5 {
                    4.0 * f - 1.0
                } else {
                    3.0 - 4.0 * f
                }
            }
            WaveFunc::Square => {
                if f < 0.5 {
                    1.0
                } else {
                    -1.0
                }
            }
            WaveFunc::Sawtooth => f,
            WaveFunc::InverseSawtooth => 1.0 - f,
            WaveFunc::Noise | WaveFunc::DistanceRamp => 0.0,
        };
        self.base + v * self.amp
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum RgbGen {
    Identity,
    IdentityLighting,
    Vertex,
    ExactVertex,
    OneMinusVertex,
    Const([f32; 3]),
    Entity,
    LightingDiffuse,
    Wave(Waveform),
    /// `teamcolor <n>`: the player's team colour (index 2 alpha, 3 beta). The client has no
    /// team colours yet and renders it as identity.
    TeamColor(u32),
    /// `teamcolorwave <n> <wave>`.
    TeamColorWave(u32, Waveform),
    /// `colorwave <r> <g> <b> <wave>`: constant colour scaled by the waveform.
    ColorWave([f32; 3], Waveform),
}

#[derive(Debug, Clone, PartialEq)]
pub enum AlphaGen {
    Identity,
    Entity,
    Vertex,
    Const(f32),
    Wave(Waveform),
}

#[derive(Debug, Clone, PartialEq)]
pub enum TcGen {
    Base,
    Lightmap,
    Environment,
    Vector([f32; 3], [f32; 3]),
}

#[derive(Debug, Clone, PartialEq)]
pub enum TcMod {
    Scroll(f32, f32),
    Scale(f32, f32),
    /// Degrees per second.
    Rotate(f32),
    Stretch(Waveform),
    Turb {
        base: f32,
        amp: f32,
        phase: f32,
        freq: f32,
    },
    Transform([f32; 6]),
}

#[derive(Debug, Clone, PartialEq)]
pub struct Stage {
    pub map: MapSource,
    pub clamp: bool,
    pub blend: Option<Blend>,
    pub alpha_func: Option<AlphaFunc>,
    pub rgb_gen: RgbGen,
    pub alpha_gen: AlphaGen,
    pub tc_gen: TcGen,
    pub tc_mods: Vec<TcMod>,
    pub depth_write: bool,
    pub depth_equal: bool,
    /// Warsow `material` stage: the diffuse image lit by the lightmap.
    pub material: bool,
    /// Shader `polygonoffset`: pulled toward the viewer so coplanar decals don't z-fight.
    pub polygon_offset: bool,
}

impl Stage {
    pub fn new(map: MapSource) -> Self {
        Self {
            map,
            clamp: false,
            blend: None,
            alpha_func: None,
            rgb_gen: RgbGen::Identity,
            alpha_gen: AlphaGen::Identity,
            tc_gen: TcGen::Base,
            tc_mods: Vec::new(),
            depth_write: true,
            depth_equal: false,
            material: false,
            polygon_offset: false,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Cull {
    #[default]
    Front,
    Back,
    None,
}

#[derive(Debug, Clone, PartialEq)]
pub struct SkyParms {
    /// Base path of the far box (`<base>_rt/_lf/_up/_dn/_bk/_ft`), if any.
    pub far_box: Option<String>,
    pub cloud_height: f32,
    pub near_box: Option<String>,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct SurfaceParms {
    pub sky: bool,
    pub nodraw: bool,
    pub trans: bool,
    pub nonsolid: bool,
    pub nolightmap: bool,
    pub fog: bool,
    pub water: bool,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Shader {
    pub name: String,
    pub stages: Vec<Stage>,
    pub cull: Cull,
    pub parms: SurfaceParms,
    pub sky: Option<SkyParms>,
    pub sort: Option<f32>,
    /// True for shaders synthesized from a plain texture because no script exists.
    pub implicit: bool,
}

impl Shader {
    /// Legacy default shader for a world surface with no script: lightmap * texture.
    pub fn implicit(name: &str) -> Self {
        let mut lightmap = Stage::new(MapSource::Lightmap);
        lightmap.tc_gen = TcGen::Lightmap;
        let mut texture = Stage::new(MapSource::Image(name.to_string()));
        texture.blend = Some(Blend {
            src: BlendFactor::DstColor,
            dst: BlendFactor::Zero,
        });
        texture.depth_write = false;
        Self {
            name: name.to_string(),
            stages: vec![lightmap, texture],
            cull: Cull::Front,
            parms: SurfaceParms::default(),
            sky: None,
            sort: None,
            implicit: true,
        }
    }

    pub fn is_sky(&self) -> bool {
        self.parms.sky || self.sky.is_some()
    }

    /// Surfaces that must not be drawn at all.
    pub fn is_hidden(&self) -> bool {
        self.parms.nodraw
    }

    /// Whether the shader sorts after opaque geometry.
    pub fn is_translucent(&self) -> bool {
        self.parms.trans
            || self.sort.is_some_and(|s| s > 8.5)
            || (!self.stages.is_empty() && self.stages.iter().all(|s| s.blend.is_some()))
    }
}
