use super::lexer::{Cursor, Tok, eval_condition};
use super::types::{
    AlphaFunc, AlphaGen, Blend, BlendFactor, Cull, MapSource, RgbGen, Shader, SkyParms, Stage,
    SurfaceParms, TcGen, TcMod, WaveFunc, Waveform,
};

/// Directives that are deliberately not interpreted. Everything else unknown produces a
/// warning, so what remains in `ShaderLib::warnings` is actionable.
///
/// Shader level: compile/editor hints (`qer_*`, `q3map_*`), texture filtering flags and
/// features the client does not implement yet (deform, portal, stencil,
/// fog volumes, soft particles, GLSL tuning).
pub const IGNORED_SHADER_DIRECTIVES: &[&str] = &[
    "nopicmip",
    "nomipmaps",
    "nocompress",
    "nofiltering",
    "smallestmipsize",
    "stenciltest",
    "deformvertexes",
    "portal",
    "entitymergable",
    "offsetmappingscale",
    "glossexponent",
    "glossintensity",
    "template",
    "softparticle",
    "forceworldoutlines",
    "fogparms",
    "fogparams",
    "skyparms2",
    "skyparmssides",
    "skip",
    "endif",
    "light",
    "tesssize",
    "forceoverlays",
    "noshadow",
    "flareshader",
    "detail",
    "smallestmipmapsize",
    "alphashadows",
    "nomodulativedlights",
];

/// Prefixes of ignored shader level directives (map compiler and editor keywords).
pub const IGNORED_SHADER_PREFIXES: &[&str] = &["qer_", "q3map_"];

/// Stage level directives that are deliberately not interpreted (cube maps, timelines,
/// distortion, cel shading and other effects the world pass does not implement).
pub const IGNORED_STAGE_DIRECTIVES: &[&str] = &[
    "cubemap",
    "shadecubemap",
    "timelinemap",
    "timelineclampmap",
    "timelinemap2",
    "timelineclampmap2",
    "distortion",
    "celshade",
    "detail",
    "greyscale",
    "grayscale",
    "surroundmap",
    "videomap",
    "skip",
    "endif",
];

fn num(args: &[String], i: usize) -> Option<f32> {
    args.get(i)?.parse().ok()
}

fn waveform(args: &[String]) -> Option<Waveform> {
    let func = match args.first()?.to_ascii_lowercase().as_str() {
        "sin" => WaveFunc::Sin,
        "triangle" => WaveFunc::Triangle,
        "square" => WaveFunc::Square,
        "sawtooth" => WaveFunc::Sawtooth,
        "inversesawtooth" | "invsawtooth" => WaveFunc::InverseSawtooth,
        "noise" | "noize" => WaveFunc::Noise,
        "distanceramp" => WaveFunc::DistanceRamp,
        _ => return None,
    };
    Some(Waveform {
        func,
        base: num(args, 1)?,
        amp: num(args, 2)?,
        phase: num(args, 3)?,
        freq: num(args, 4)?,
    })
}

fn blend_factor(name: &str) -> Option<BlendFactor> {
    Some(match name.to_ascii_lowercase().trim_start_matches("gl_") {
        "zero" => BlendFactor::Zero,
        "one" => BlendFactor::One,
        "src_color" => BlendFactor::SrcColor,
        "one_minus_src_color" => BlendFactor::OneMinusSrcColor,
        "dst_color" => BlendFactor::DstColor,
        "one_minus_dst_color" => BlendFactor::OneMinusDstColor,
        "src_alpha" => BlendFactor::SrcAlpha,
        "one_minus_src_alpha" => BlendFactor::OneMinusSrcAlpha,
        "dst_alpha" => BlendFactor::DstAlpha,
        "one_minus_dst_alpha" => BlendFactor::OneMinusDstAlpha,
        _ => return None,
    })
}

fn parse_blend(args: &[String]) -> Option<Blend> {
    let first = args.first()?.to_ascii_lowercase();
    let (src, dst) = match first.as_str() {
        "add" => (BlendFactor::One, BlendFactor::One),
        "filter" => (BlendFactor::DstColor, BlendFactor::Zero),
        "blend" => (BlendFactor::SrcAlpha, BlendFactor::OneMinusSrcAlpha),
        // Not blend modes: the legacy parser falls back to additive for them.
        "decal" | "filterlighting" => (BlendFactor::One, BlendFactor::One),
        _ => (blend_factor(&first)?, blend_factor(args.get(1)?)?),
    };
    Some(Blend { src, dst })
}

fn parse_rgbgen(args: &[String]) -> Option<RgbGen> {
    Some(match args.first()?.to_ascii_lowercase().as_str() {
        "identity" => RgbGen::Identity,
        "identitylighting" | "lightingidentity" => RgbGen::IdentityLighting,
        "vertex" => RgbGen::Vertex,
        "exactvertex" => RgbGen::ExactVertex,
        "oneminusvertex" => RgbGen::OneMinusVertex,
        "entity" => RgbGen::Entity,
        "lightingdiffuse" => RgbGen::LightingDiffuse,
        "teamcolor" | "custom" => RgbGen::TeamColor(args.get(1)?.parse().ok()?),
        "teamcolorwave" | "customwave" => {
            RgbGen::TeamColorWave(args.get(1)?.parse().ok()?, waveform(&args[2..])?)
        }
        "colorwave" => RgbGen::ColorWave(
            [num(args, 1)?, num(args, 2)?, num(args, 3)?],
            waveform(&args[4..])?,
        ),
        "const" | "constant" => {
            let inner: Vec<String> = args[1..]
                .iter()
                .filter(|a| *a != "(" && *a != ")")
                .map(|a| a.trim_matches(['(', ')']).to_string())
                .filter(|a| !a.is_empty())
                .collect();
            RgbGen::Const([num(&inner, 0)?, num(&inner, 1)?, num(&inner, 2)?])
        }
        "wave" => RgbGen::Wave(waveform(&args[1..])?),
        _ => return None,
    })
}

fn parse_alphagen(args: &[String]) -> Option<AlphaGen> {
    Some(match args.first()?.to_ascii_lowercase().as_str() {
        "vertex" | "exactvertex" => AlphaGen::Vertex,
        "const" | "constant" => AlphaGen::Const(num(args, 1)?),
        "wave" => AlphaGen::Wave(waveform(&args[1..])?),
        _ => AlphaGen::Identity,
    })
}

fn parse_tcmod(args: &[String]) -> Option<TcMod> {
    Some(match args.first()?.to_ascii_lowercase().as_str() {
        "scroll" => TcMod::Scroll(num(args, 1)?, num(args, 2)?),
        "scale" => TcMod::Scale(num(args, 1)?, num(args, 2)?),
        "rotate" => TcMod::Rotate(num(args, 1)?),
        "stretch" => TcMod::Stretch(waveform(&args[1..])?),
        "turb" => {
            // Both `turb base amp phase freq` and the older `turb amp phase freq` exist.
            if args.len() >= 5 {
                TcMod::Turb {
                    base: num(args, 1)?,
                    amp: num(args, 2)?,
                    phase: num(args, 3)?,
                    freq: num(args, 4)?,
                }
            } else {
                TcMod::Turb {
                    base: 0.0,
                    amp: num(args, 1)?,
                    phase: num(args, 2)?,
                    freq: num(args, 3)?,
                }
            }
        }
        "transform" => TcMod::Transform([
            num(args, 1)?,
            num(args, 2)?,
            num(args, 3)?,
            num(args, 4)?,
            num(args, 5)?,
            num(args, 6)?,
        ]),
        _ => return None,
    })
}

fn parse_tcgen(args: &[String]) -> Option<TcGen> {
    Some(match args.first()?.to_ascii_lowercase().as_str() {
        "base" | "texture" => TcGen::Base,
        "lightmap" => TcGen::Lightmap,
        "environment" => TcGen::Environment,
        "vector" => {
            let inner: Vec<String> = args[1..]
                .iter()
                .flat_map(|a| a.split(['(', ')']).map(str::to_string).collect::<Vec<_>>())
                .filter(|a| !a.is_empty())
                .collect();
            TcGen::Vector(
                [num(&inner, 0)?, num(&inner, 1)?, num(&inner, 2)?],
                [num(&inner, 3)?, num(&inner, 4)?, num(&inner, 5)?],
            )
        }
        _ => return None,
    })
}

fn parse_map(args: &[String]) -> Option<MapSource> {
    let name = args.first()?;
    Some(match name.to_ascii_lowercase().as_str() {
        "$lightmap" => MapSource::Lightmap,
        "$whiteimage" | "*white" => MapSource::White,
        // Dynamic render targets and the like have no static image.
        n if n.starts_with('$') => MapSource::White,
        _ => MapSource::Image(name.clone()),
    })
}

/// Parses one stage body; the cursor sits just after the opening brace.
fn parse_stage(cur: &mut Cursor, warnings: &mut Vec<String>, shader: &str) -> Stage {
    let mut stage = Stage::new(MapSource::White);
    let mut explicit_depth_write = false;
    loop {
        cur.skip_newlines();
        match cur.peek() {
            None | Some(Tok::Close) => {
                cur.pos += 1;
                break;
            }
            Some(Tok::Open) => {
                cur.pos += 1;
                continue;
            }
            Some(Tok::Newline) => unreachable!(),
            Some(Tok::Word(key)) => {
                let key = key.to_ascii_lowercase();
                cur.pos += 1;
                let args = cur.args();
                if key == "if" {
                    if !eval_condition(&args) {
                        cur.skip_to_endif();
                    }
                    continue;
                }
                // `$1`-style arguments belong to unexpanded `template` shaders.
                let templated = args.iter().any(|a| a.starts_with('$'));
                let mut bad = |what: &str| {
                    if !templated {
                        warnings.push(format!("{shader}: malformed {what} `{}`", args.join(" ")));
                    }
                };
                match key.as_str() {
                    "map" | "clampmap" => match parse_map(&args) {
                        Some(map) => {
                            stage.map = map;
                            stage.clamp = key == "clampmap";
                        }
                        None => bad(&key),
                    },
                    "animmap" | "animclampmap" => match num(&args, 0) {
                        Some(fps) if args.len() > 1 => {
                            stage.map = MapSource::Anim {
                                fps,
                                frames: args[1..].to_vec(),
                            };
                            stage.clamp = key == "animclampmap";
                        }
                        _ => bad(&key),
                    },
                    "blendfunc" => match parse_blend(&args) {
                        Some(b) => stage.blend = Some(b),
                        None => bad("blendfunc"),
                    },
                    "alphafunc" => {
                        stage.alpha_func = match args.first().map(|a| a.to_ascii_uppercase()) {
                            Some(a) if a == "GT0" => Some(AlphaFunc::Gt0),
                            Some(a) if a == "LT128" => Some(AlphaFunc::Lt128),
                            Some(a) if a == "GE128" => Some(AlphaFunc::Ge128),
                            _ => {
                                bad("alphafunc");
                                None
                            }
                        }
                    }
                    "rgbgen" => match parse_rgbgen(&args) {
                        Some(g) => stage.rgb_gen = g,
                        None => bad("rgbgen"),
                    },
                    "alphagen" => match parse_alphagen(&args) {
                        Some(g) => stage.alpha_gen = g,
                        None => bad("alphagen"),
                    },
                    "tcgen" | "texgen" => match parse_tcgen(&args) {
                        Some(g) => stage.tc_gen = g,
                        None => bad("tcgen"),
                    },
                    "tcmod" => match parse_tcmod(&args) {
                        Some(m) => stage.tc_mods.push(m),
                        None => bad("tcmod"),
                    },
                    "material" => {
                        // Without arguments the shader's own name is the diffuse image.
                        stage.map = MapSource::Image(
                            args.first().cloned().unwrap_or_else(|| shader.to_string()),
                        );
                        stage.material = true;
                    }
                    "depthwrite" => explicit_depth_write = true,
                    "depthfunc" => {
                        stage.depth_equal = args
                            .first()
                            .is_some_and(|a| a.eq_ignore_ascii_case("equal"));
                    }
                    k if IGNORED_STAGE_DIRECTIVES.contains(&k)
                        || IGNORED_SHADER_PREFIXES.iter().any(|p| k.starts_with(p))
                        || k.starts_with('$') => {}
                    _ => warnings.push(format!("{shader}: unknown stage directive `{key}`")),
                }
            }
        }
    }
    stage.depth_write = explicit_depth_write || (stage.blend.is_none());
    stage
}

pub(super) fn parse_shader_body(
    cur: &mut Cursor,
    name: &str,
    warnings: &mut Vec<String>,
) -> Shader {
    let mut shader = Shader {
        name: name.to_string(),
        stages: Vec::new(),
        cull: Cull::Front,
        parms: SurfaceParms::default(),
        sky: None,
        sort: None,
        implicit: false,
    };
    let mut polygon_offset = false;
    loop {
        cur.skip_newlines();
        match cur.peek() {
            None => break,
            Some(Tok::Close) => {
                cur.pos += 1;
                break;
            }
            Some(Tok::Open) => {
                cur.pos += 1;
                let stage = parse_stage(cur, warnings, name);
                if stage.material {
                    // Same layering as the implicit shader: lightmap, then diffuse filter.
                    let mut lit = Stage::new(MapSource::Lightmap);
                    lit.tc_gen = TcGen::Lightmap;
                    shader.stages.push(lit);
                    let mut diffuse = stage;
                    diffuse.blend = Some(Blend {
                        src: BlendFactor::DstColor,
                        dst: BlendFactor::Zero,
                    });
                    diffuse.depth_write = false;
                    shader.stages.push(diffuse);
                } else {
                    shader.stages.push(stage);
                }
            }
            Some(Tok::Newline) => unreachable!(),
            Some(Tok::Word(key)) => {
                let key = key.to_ascii_lowercase();
                cur.pos += 1;
                let args = cur.args();
                if key == "if" {
                    if !eval_condition(&args) {
                        cur.skip_to_endif();
                    }
                    continue;
                }
                match key.as_str() {
                    "cull" => {
                        shader.cull = match args.first().map(|a| a.to_ascii_lowercase()) {
                            Some(a) if matches!(a.as_str(), "none" | "twosided" | "disable") => {
                                Cull::None
                            }
                            Some(a) if matches!(a.as_str(), "back" | "backside" | "backsided") => {
                                Cull::Back
                            }
                            _ => Cull::Front,
                        }
                    }
                    "surfaceparm" => {
                        if let Some(p) = args.first() {
                            match p.to_ascii_lowercase().as_str() {
                                "sky" => shader.parms.sky = true,
                                "nodraw" | "skip" => shader.parms.nodraw = true,
                                "trans" | "translucent" => shader.parms.trans = true,
                                "nonsolid" => shader.parms.nonsolid = true,
                                "nolightmap" => shader.parms.nolightmap = true,
                                "fog" => shader.parms.fog = true,
                                "water" => shader.parms.water = true,
                                _ => {}
                            }
                        }
                    }
                    "skyparms" => {
                        let part = |i: usize| {
                            args.get(i)
                                .filter(|a| a.as_str() != "-")
                                .map(|a| a.to_string())
                        };
                        shader.sky = Some(SkyParms {
                            far_box: part(0),
                            cloud_height: num(&args, 1).unwrap_or(128.0),
                            near_box: part(2),
                        });
                        shader.parms.sky = true;
                    }
                    "polygonoffset" => polygon_offset = true,
                    "sort" => {
                        shader.sort = args.first().and_then(|a| {
                            a.parse().ok().or(match a.to_ascii_lowercase().as_str() {
                                "portal" => Some(2.0),
                                "sky" => Some(2.0),
                                "opaque" => Some(3.0),
                                "decal" => Some(4.0),
                                "banner" => Some(6.0),
                                "underwater" => Some(8.0),
                                "additive" => Some(9.0),
                                "nearest" => Some(16.0),
                                _ => None,
                            })
                        });
                    }
                    k if IGNORED_SHADER_DIRECTIVES.contains(&k)
                        || IGNORED_SHADER_PREFIXES.iter().any(|p| k.starts_with(p)) => {}
                    _ => warnings.push(format!("{name}: unknown directive `{key}`")),
                }
            }
        }
    }
    if polygon_offset {
        shader.sort.get_or_insert(4.0);
        for stage in &mut shader.stages {
            stage.polygon_offset = true;
        }
    }
    shader
}
