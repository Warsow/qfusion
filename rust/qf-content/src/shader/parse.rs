use std::collections::HashMap;

use super::lexer::{Cursor, Tok, eval_condition};
use super::library::key;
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
/// distortion and other effects the world pass does not implement).
pub const IGNORED_STAGE_DIRECTIVES: &[&str] = &[
    "cubemap",
    "shadecubemap",
    "timelinemap",
    "timelineclampmap",
    "timelinemap2",
    "timelineclampmap2",
    "distortion",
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
        "entity" => AlphaGen::Entity,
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
/// Returns `None` for cubemap-only stages (`cubemap`, `shadecubemap`, `surroundmap`) that
/// carry no 2D map so they do not turn into flat `$whiteimage` draws.
fn parse_stage(cur: &mut Cursor, warnings: &mut Vec<String>, shader: &str) -> Option<Stage> {
    let mut stage = Stage::new(MapSource::White);
    let mut explicit_depth_write = false;
    let mut has_map = false;
    let mut cubemap_only = false;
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
                            has_map = true;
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
                            has_map = true;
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
                        has_map = true;
                    }
                    "celshade" => match parse_map(&args) {
                        Some(map) if args.len() >= 2 => {
                            stage.map = map;
                            has_map = true;
                        }
                        _ => bad("celshade"),
                    },
                    "cubemap" | "shadecubemap" | "surroundmap" => {
                        cubemap_only = true;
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
    if cubemap_only && !has_map {
        return None;
    }
    stage.depth_write = explicit_depth_write || (stage.blend.is_none());
    Some(stage)
}

fn expand_word(word: &str, args: &[String]) -> Option<String> {
    if !word.contains('$') {
        return Some(word.to_string());
    }
    let bytes = word.as_bytes();
    let mut out = String::with_capacity(word.len());
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == b'$' {
            let mut j = i + 1;
            let mut index = 0usize;
            while j < bytes.len() && bytes[j].is_ascii_digit() {
                index = index
                    .saturating_mul(10)
                    .saturating_add((bytes[j] - b'0') as usize);
                j += 1;
            }
            if j > i + 1 && index > 0 {
                out.push_str(args.get(index - 1)?);
                i = j;
                continue;
            }
        }
        let ch = word[i..].chars().next().unwrap();
        out.push(ch);
        i += ch.len_utf8();
    }
    Some(out)
}

fn expand_template(body: &[Tok], args: &[String]) -> Option<Vec<Tok>> {
    body.iter()
        .map(|tok| match tok {
            Tok::Word(w) => expand_word(w, args).map(Tok::Word),
            other => Some(other.clone()),
        })
        .collect()
}

pub(super) fn parse_shader_body(
    cur: &mut Cursor,
    name: &str,
    templates: &HashMap<String, Vec<Tok>>,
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
    let mut active_templates = Vec::new();
    parse_into_shader(
        cur,
        name,
        &mut shader,
        &mut polygon_offset,
        Some(templates),
        &mut active_templates,
        warnings,
    );
    if polygon_offset {
        shader.sort.get_or_insert(4.0);
        for stage in &mut shader.stages {
            stage.polygon_offset = true;
        }
    }
    shader
}

fn parse_into_shader(
    cur: &mut Cursor,
    name: &str,
    shader: &mut Shader,
    polygon_offset: &mut bool,
    templates: Option<&HashMap<String, Vec<Tok>>>,
    active_templates: &mut Vec<String>,
    warnings: &mut Vec<String>,
) {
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
                let Some(mut stage) = parse_stage(cur, warnings, name) else {
                    continue;
                };
                if stage.material
                    && stage.blend.is_none()
                    && stage.alpha_func.is_none()
                    && !shader.parms.nolightmap
                    && !matches!(stage.rgb_gen, RgbGen::Vertex | RgbGen::ExactVertex)
                {
                    // Same layering as the implicit shader: lightmap, then diffuse filter.
                    let mut lit = Stage::new(MapSource::Lightmap);
                    lit.tc_gen = TcGen::Lightmap;
                    shader.stages.push(lit);
                    stage.blend = Some(Blend {
                        src: BlendFactor::DstColor,
                        dst: BlendFactor::Zero,
                    });
                    stage.depth_write = false;
                    shader.stages.push(stage);
                } else {
                    if stage.material
                        && stage.blend.is_none()
                        && shader.parms.nolightmap
                        && stage.rgb_gen == RgbGen::Identity
                    {
                        stage.rgb_gen = RgbGen::Vertex;
                    }
                    shader.stages.push(stage);
                }
            }
            Some(Tok::Newline) => unreachable!(),
            Some(Tok::Word(word)) => {
                let word = word.to_ascii_lowercase();
                cur.pos += 1;
                let args = cur.args();
                if word == "if" {
                    if !eval_condition(&args) {
                        cur.skip_to_endif();
                    }
                    continue;
                }
                match word.as_str() {
                    "template" => {
                        if let (Some(templates), Some(tpl_name)) = (templates, args.first())
                            && let Some(tpl_body) = templates.get(&key(tpl_name))
                            && let Some(expanded) = expand_template(tpl_body, &args[1..])
                        {
                            let mut sub = Cursor {
                                toks: expanded,
                                pos: 0,
                            };
                            let template_key = key(tpl_name);
                            if active_templates.contains(&template_key) {
                                // Legacy scripts contain a few no-op direct self-calls. Keep those
                                // silent, but diagnose genuine multi-template cycles.
                                if active_templates.len() > 1
                                    || active_templates.last() != Some(&template_key)
                                {
                                    warnings.push(format!(
                                        "{name}: template cycle detected: {} -> {}",
                                        active_templates.join(" -> "),
                                        template_key
                                    ));
                                }
                            } else if active_templates.len() >= 16 {
                                warnings.push(format!(
                                    "{name}: template expansion exceeded depth 16 at `{template_key}`"
                                ));
                            } else {
                                active_templates.push(template_key);
                                parse_into_shader(
                                    &mut sub,
                                    name,
                                    shader,
                                    polygon_offset,
                                    Some(templates),
                                    active_templates,
                                    warnings,
                                );
                                active_templates.pop();
                            }
                        }
                    }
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
                    "polygonoffset" => *polygon_offset = true,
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
                    _ => warnings.push(format!("{name}: unknown directive `{word}`")),
                }
            }
        }
    }
}
