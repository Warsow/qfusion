/// Source of pixels for one shader stage.
///
/// The parser maps built-in lightmap and white sources, regular image paths, and animated
/// image lists into this GPU-independent representation.
#[derive(Debug, Clone, PartialEq)]
pub enum MapSource {
    /// `map $lightmap`: sample the BSP lightmap of the surface.
    ///
    /// The stage has no standalone image name.
    Lightmap,
    /// `map $whiteimage`, `map *white`, or an unresolved dynamic `$...` render source.
    ///
    /// The parser uses this shared source because it does not allocate dynamic render targets.
    White,
    /// A regular image path supplied by `map`, `clampmap`, `animmap`, `material`, or `celshade`.
    Image(String),
    /// `animmap <fps> <frames...>` or `animclampmap <fps> <frames...>`.
    ///
    /// `fps` is frames per second and `frames` remain in their script order.
    Anim {
        /// Animation playback rate in frames per second.
        fps: f32,
        /// Image names used by the animation, in playback order.
        frames: Vec<String>,
    },
}

/// One source or destination factor in a framebuffer blend.
///
/// These values correspond to the legacy blend-factor names accepted by `blendfunc`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BlendFactor {
    /// Multiply the source or destination contribution by zero.
    Zero,
    /// Multiply the source or destination contribution by one.
    One,
    /// Use the source fragment's RGB color.
    SrcColor,
    /// Use one minus the source fragment's RGB color.
    OneMinusSrcColor,
    /// Use the destination fragment's RGB color.
    DstColor,
    /// Use one minus the destination fragment's RGB color.
    OneMinusDstColor,
    /// Use the source fragment alpha.
    SrcAlpha,
    /// Use one minus the source fragment alpha.
    OneMinusSrcAlpha,
    /// Use the destination fragment alpha.
    DstAlpha,
    /// Use one minus the destination fragment alpha.
    OneMinusDstAlpha,
}

/// A pair of source and destination framebuffer blend factors.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Blend {
    /// Factor applied to the incoming fragment.
    pub src: BlendFactor,
    /// Factor applied to the existing framebuffer fragment.
    pub dst: BlendFactor,
}

/// Alpha comparison applied before a shader stage is drawn.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AlphaFunc {
    /// Accept fragments with alpha greater than zero.
    Gt0,
    /// Accept fragments with alpha less than 128.
    Lt128,
    /// Accept fragments with alpha greater than or equal to 128.
    Ge128,
}

/// Periodic or distance-based function used by RGB, alpha, or texture animation.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum WaveFunc {
    /// `sin`: one cycle follows `sin(2*pi * (phase + time * freq))`.
    Sin,
    /// `triangle`: a linear periodic waveform ranging from `-1` to `1`.
    Triangle,
    /// `square`: `1` for the first half-cycle and `-1` for the second.
    Square,
    /// `sawtooth`: a linear ramp from `0` toward `1` over one cycle.
    Sawtooth,
    /// `inversesawtooth`: a linear ramp from `1` toward `0` over one cycle.
    InverseSawtooth,
    /// `noise`/`noize`: a legacy name retained by the parser.
    ///
    /// The current CPU implementation produces the zero oscillator value, so the result
    /// is `base` rather than random noise.
    Noise,
    /// `wave distanceramp v0 v1 d0 d1`: `v0` up to distance `d0`, `v1` from `d1`, linear in
    /// between. The waveform fields hold `v0 v1 d0 d1` in `base amp phase freq` order.
    DistanceRamp,
}

/// Parsed parameters for a legacy shader waveform or distance ramp.
///
/// Time-based waveforms use cycles per second and fractional-cycle phase.  Distance ramps
/// interpret the fields as near value, far value, near distance, and far distance.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Waveform {
    /// Oscillator or distance-ramp function.
    pub func: WaveFunc,
    /// Normal waveform offset.  For a distance ramp, this is the near value `v0`.
    pub base: f32,
    /// Normal waveform amplitude.  For a distance ramp, this is the far value `v1`.
    pub amp: f32,
    /// Normal waveform phase in cycles.  For a distance ramp, this is the near distance `d0`.
    pub phase: f32,
    /// Normal waveform frequency in cycles per second.  For a distance ramp, this is the far
    /// distance `d1`.
    pub freq: f32,
}

impl Waveform {
    /// Evaluates a distance ramp for a viewer-to-surface `distance`.
    ///
    /// The ramp fields are interpreted as `v0`, `v1`, `d0`, and `d1` in
    /// [`Waveform::base`](crate::shader::Waveform::base), [`Waveform::amp`](crate::shader::Waveform::amp), [`Waveform::phase`](crate::shader::Waveform::phase), and
    /// [`Waveform::freq`](crate::shader::Waveform::freq) order.  For `d1 > d0`, values at or before `d0` are `v0`,
    /// values at or after `d1` are `v1`, and distances in between are linearly interpolated.
    /// If `d1 <= d0`, the function returns `v1` at `distance >= d1` and `v0` otherwise.
    ///
    /// # Examples
    ///
    /// ```
    /// use qf_content::shader::{WaveFunc, Waveform};
    ///
    /// let ramp = Waveform {
    ///     func: WaveFunc::DistanceRamp,
    ///     base: 0.0,
    ///     amp: 1.0,
    ///     phase: 100.0,
    ///     freq: 200.0,
    /// };
    /// assert_eq!(ramp.distance_ramp(50.0), 0.0);
    /// assert_eq!(ramp.distance_ramp(150.0), 0.5);
    /// assert_eq!(ramp.distance_ramp(250.0), 1.0);
    /// ```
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

    /// Evaluates this waveform at `time` seconds.
    ///
    /// The time argument is independent of frame rate.  The phase and time-adjusted
    /// frequency are first reduced to a fractional cycle.  For periodic variants,
    /// `base + oscillator * amp` is returned.  A distance ramp has no viewer distance in
    /// this CPU API, so [`Waveform::distance_ramp`](crate::shader::Waveform::distance_ramp) is called with positive infinity and
    /// produces the far value `amp` (normally `v1`).  The noise variant is currently
    /// implemented as zero after the phase calculation.
    ///
    /// # Examples
    ///
    /// ```
    /// use qf_content::shader::{WaveFunc, Waveform};
    ///
    /// let wave = Waveform {
    ///     func: WaveFunc::Sin,
    ///     base: 1.0,
    ///     amp: 0.5,
    ///     phase: 0.0,
    ///     freq: 0.25,
    /// };
    /// assert!((wave.eval(1.0) - 1.5).abs() < 1e-6);
    /// assert!((wave.eval(2.0) - 1.0).abs() < 1e-6);
    ///
    /// let square = Waveform {
    ///     func: WaveFunc::Square,
    ///     base: 0.0,
    ///     amp: 1.0,
    ///     freq: 1.0,
    ///     ..wave
    /// };
    /// assert_eq!(square.eval(0.25), 1.0);
    /// assert_eq!(square.eval(0.75), -1.0);
    /// ```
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

/// RGB source for a shader stage.
///
/// This is the parser's record of `rgbgen`; CPU or GPU consumers decide how to combine
/// it with vertex and entity colours.
#[derive(Debug, Clone, PartialEq)]
pub enum RgbGen {
    /// Leave RGB at the shader or framebuffer's identity value (`1, 1, 1`).
    Identity,
    /// Legacy `identityLighting`/`lightingIdentity` spelling.
    ///
    /// It is parsed as a distinct value but is rendered as identity by the current consumers.
    IdentityLighting,
    /// Use the vertex RGB value.
    Vertex,
    /// `exactVertex`: use the vertex RGB value without the usual lighting adjustment.
    ExactVertex,
    /// Use one minus each vertex RGB component.
    OneMinusVertex,
    /// Use the tuple `(r, g, b)` as an unchanging RGB value.
    Const([f32; 3]),
    /// Use entity-provided RGB.
    Entity,
    /// Apply diffuse-lighting semantics to the RGB channel.
    LightingDiffuse,
    /// Scale a neutral RGB value by a periodic [`Waveform`](crate::shader::Waveform).
    Wave(Waveform),
    /// `teamcolor <n>` or `custom <n>`: select a team-colour slot.
    ///
    /// Index `3` denotes beta; other parsed indices use the alpha team slot in clients that
    /// implement team-colour lookup.  The tuple stores the raw index.
    TeamColor(u32),
    /// `teamcolorwave <n> <wave>` or `customwave <n> <wave>`:
    /// scale the selected team colour by a periodic value.
    TeamColorWave(u32, Waveform),
    /// `colorwave <r> <g> <b> <wave>`: constant RGB scaled by the waveform result.
    ColorWave([f32; 3], Waveform),
}

/// Alpha source for a shader stage.
///
/// Identity is one, while entity, vertex, constant, and waveform sources retain their
/// legacy meanings for the renderer to evaluate.
#[derive(Debug, Clone, PartialEq)]
pub enum AlphaGen {
    /// Use alpha `1.0`.
    Identity,
    /// Use the entity-provided alpha.
    Entity,
    /// Use the vertex alpha.
    Vertex,
    /// Use a constant alpha value.
    Const(f32),
    /// Evaluate a periodic [`Waveform`](crate::shader::Waveform) for alpha.
    Wave(Waveform),
}

/// Source of texture coordinates for a shader stage.
#[derive(Debug, Clone, PartialEq)]
pub enum TcGen {
    /// Use the stage's existing or map-specific base texture coordinates.
    Base,
    /// Use surface lightmap texture coordinates.
    Lightmap,
    /// Generate spherical/environment texture coordinates.
    Environment,
    /// Use explicit S and T vectors.
    ///
    /// The first array is the S vector and the second is the T vector.
    Vector([f32; 3], [f32; 3]),
}

/// Ordered CPU-side texture-coordinate modification.
///
/// Modifiers are parsed in script order and remain applicable by consumers as a sequence.
#[derive(Debug, Clone, PartialEq)]
pub enum TcMod {
    /// Scroll texture coordinates by `(u-rate, v-rate)` per second.
    Scroll(f32, f32),
    /// Scale texture coordinates by `(u-scale, v-scale)`.
    Scale(f32, f32),
    /// Rotate texture coordinates around the texture center at degrees per second.
    Rotate(f32),
    /// Stretch texture coordinates by the reciprocal of a periodic waveform value.
    ///
    /// The consumer normally substitutes a scale of `1.0` when the evaluated value is near zero.
    Stretch(Waveform),
    /// Add a sinusoidal turbulence offset to the texture coordinates.
    Turb {
        /// Constant U offset added by the turbulence function.
        base: f32,
        /// Turbulence amplitude.
        amp: f32,
        /// Phase in cycles, normally combined with elapsed time.
        phase: f32,
        /// Frequency in cycles per second.
        freq: f32,
    },
    /// Apply the six coefficients of a 2D affine texture transform.
    ///
    /// Consumers use coefficient order `[m0, m1, m2, m3, m4, m5]`, with the formulas
    /// `u' = m0*u + m2*v + m4` and `v' = m1*u + m3*v + m5`.
    Transform([f32; 6]),
}

/// One rendering pass in a parsed shader.
///
/// The defaults are identity RGB and alpha, base texture coordinates, enabled depth writing,
/// no blending or alpha test, and no clamp or texture modifications.
#[derive(Debug, Clone, PartialEq)]
pub struct Stage {
    /// Image or generated source used by this pass.
    pub map: MapSource,
    /// Whether `clampmap` or `animclampmap` clamps texture coordinates instead of repeating.
    pub clamp: bool,
    /// Optional source/destination framebuffer blend equation.
    pub blend: Option<Blend>,
    /// Optional alpha-test function.
    pub alpha_func: Option<AlphaFunc>,
    /// RGB generation source or mode.
    pub rgb_gen: RgbGen,
    /// Alpha generation source or mode.
    pub alpha_gen: AlphaGen,
    /// Texture-coordinate source mode.
    pub tc_gen: TcGen,
    /// Texture-coordinate modifiers in script order.
    pub tc_mods: Vec<TcMod>,
    /// Whether this pass writes the depth buffer.
    ///
    /// Script stages write depth unless a blend was present and no explicit `depthWrite`
    /// directive was given.
    pub depth_write: bool,
    /// Whether `depthfunc equal` was selected.
    pub depth_equal: bool,
    /// Warsow `material` stage: the diffuse image lit by the lightmap.
    ///
    /// With suitable defaults the parser expands this into a lightmap stage followed by a
    /// diffuse filter stage.
    pub material: bool,
    /// Shader `polygonoffset`: pulled toward the viewer so coplanar decals don't z-fight.
    pub polygon_offset: bool,
}

impl Stage {
    /// Creates a stage with identity/default rendering and depth writing enabled.
    ///
    /// The initial RGB and alpha generators are [`RgbGen::Identity`](crate::shader::RgbGen::Identity) and
    /// [`AlphaGen::Identity`](crate::shader::AlphaGen::Identity), texture coordinates come from [`TcGen::Base`](crate::shader::TcGen::Base), no texture
    /// modifiers or alpha/blend functions are set, and depth equality is disabled.
    ///
    /// # Examples
    ///
    /// ```
    /// use qf_content::shader::{AlphaGen, MapSource, RgbGen, Stage, TcGen};
    ///
    /// let stage = Stage::new(MapSource::White);
    /// assert_eq!(stage.rgb_gen, RgbGen::Identity);
    /// assert_eq!(stage.alpha_gen, AlphaGen::Identity);
    /// assert_eq!(stage.tc_gen, TcGen::Base);
    /// assert!(stage.depth_write);
    /// ```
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

/// Face-culling policy for a parsed shader.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Cull {
    /// Default front-face culling mode.
    #[default]
    Front,
    /// Cull back faces (`cull back`, `backside`, or `backsided`).
    Back,
    /// Disable face culling (`cull none`, `twosided`, or `disable`).
    None,
}

/// Legacy sky-box paths and cloud height from `skyparms`.
#[derive(Debug, Clone, PartialEq)]
pub struct SkyParms {
    /// Base path of the far box (`<base>_rt/_lf/_up/_dn/_bk/_ft`), if any.
    pub far_box: Option<String>,
    /// Cloud height read from `skyparms`; defaults to `128.0` if absent or malformed.
    pub cloud_height: f32,
    /// Base path of the near box (`<base>_rt/_lf/_up/_dn/_bk/_ft`), if any.
    pub near_box: Option<String>,
}

/// Common BSP and renderer surface flags extracted from `surfaceparm` directives.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct SurfaceParms {
    /// From `surfaceparm sky`.
    pub sky: bool,
    /// From `surfaceparm nodraw` or `surfaceparm skip`.
    pub nodraw: bool,
    /// From `surfaceparm trans` or `surfaceparm translucent`.
    pub trans: bool,
    /// From `surfaceparm nonsolid`.
    pub nonsolid: bool,
    /// From `surfaceparm nolightmap`.
    pub nolightmap: bool,
    /// From `surfaceparm fog`.
    pub fog: bool,
    /// From `surfaceparm water`.
    pub water: bool,
}

/// Parsed Quake 3/qfusion shader script description.
///
/// A shader consists of one or more ordered stages plus face culling, surface flags,
/// optional sky parameters, sort information, and an implicit-script marker.
#[derive(Debug, Clone, PartialEq)]
pub struct Shader {
    /// Shader name exactly as the script parser first encountered it.
    ///
    /// Lookup itself is normalized and case-insensitive; this field preserves the block name.
    pub name: String,
    /// Ordered rendering passes parsed from the shader body.
    pub stages: Vec<Stage>,
    /// Face-culling mode for the shader.
    pub cull: Cull,
    /// Surface flags used by BSP and rendering consumers.
    pub parms: SurfaceParms,
    /// Legacy sky-box paths and height, if `skyparms` or `surfaceparm sky` selected a sky.
    pub sky: Option<SkyParms>,
    /// Optional numeric sort value or resolved legacy sort keyword.
    ///
    /// Keywords map to: portal/sky `2.0`, opaque `3.0`, decal `4.0`, banner `6.0`,
    /// underwater `8.0`, additive `9.0`, and nearest `16.0`.
    pub sort: Option<f32>,
    /// True for shaders synthesized from a plain texture because no script exists.
    pub implicit: bool,
}

impl Shader {
    /// Creates the legacy default for a world surface with no script.
    ///
    /// The returned shader has an implicit lightmap pass and a filtered diffuse texture pass:
    /// the lightmap pass uses [`TcGen::Lightmap`](crate::shader::TcGen::Lightmap), the texture pass uses
    /// [`BlendFactor::DstColor`](crate::shader::BlendFactor::DstColor) over [`BlendFactor::Zero`](crate::shader::BlendFactor::Zero), and it does not write depth.
    /// Culling is [`Cull::Front`](crate::shader::Cull::Front) and [`Shader::implicit`](crate::shader::Shader::implicit) is set to `true`.
    ///
    /// # Examples
    ///
    /// ```
    /// use qf_content::shader::{MapSource, Shader};
    ///
    /// let shader = Shader::implicit("textures/example/wall");
    /// assert!(shader.implicit);
    /// assert_eq!(shader.stages.len(), 2);
    /// assert_eq!(
    ///     shader.stages[1].map,
    ///     MapSource::Image("textures/example/wall".into())
    /// );
    /// ```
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

    /// Reports whether this is classified as a sky by a surface flag or `skyparms`.
    pub fn is_sky(&self) -> bool {
        self.parms.sky || self.sky.is_some()
    }

    /// Reports whether the shader is hidden by `surfaceparm nodraw` or `surfaceparm skip`.
    pub fn is_hidden(&self) -> bool {
        self.parms.nodraw
    }

    /// Reports whether the shader should be treated as translucent.
    ///
    /// This is true for `surfaceparm trans`/`translucent`, a numeric or keyword sort strictly
    /// greater than `8.5`, or a non-empty stage list in which every stage has a blend.
    pub fn is_translucent(&self) -> bool {
        self.parms.trans
            || self.sort.is_some_and(|s| s > 8.5)
            || (!self.stages.is_empty() && self.stages.iter().all(|s| s.blend.is_some()))
    }
}
