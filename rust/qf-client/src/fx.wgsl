// Unlit 3D weapon projectiles, hit models, billboard sprites, and view-aligned beams.

struct View {
    mvp: mat4x4<f32>,
};

struct Draw {
    model: mat4x4<f32>,
    tc0: vec4<f32>,
    tc1: vec4<f32>,
    color: vec4<f32>,
    // x: alpha func (0 none, 1 gt0, 2 lt128, 3 ge128), y: force opaque alpha (1 opaque, 0 blended).
    alpha_test: vec4<u32>,
};

@group(0) @binding(0) var<uniform> view: View;
@group(1) @binding(0) var<uniform> draw: Draw;
@group(2) @binding(0) var tex: texture_2d<f32>;
@group(2) @binding(1) var tex_sampler: sampler;

struct VsIn {
    @location(0) position: vec3<f32>,
    @location(1) uv: vec2<f32>,
};

struct VsOut {
    @builtin(position) pos: vec4<f32>,
    @location(0) uv: vec2<f32>,
};

@vertex
fn vs_main(in: VsIn) -> VsOut {
    var out: VsOut;
    out.pos = view.mvp * (draw.model * vec4<f32>(in.position, 1.0));
    out.uv = vec2<f32>(
        draw.tc0.x * in.uv.x + draw.tc0.y * in.uv.y + draw.tc0.z,
        draw.tc1.x * in.uv.x + draw.tc1.y * in.uv.y + draw.tc1.z,
    );
    return out;
}

@fragment
fn fs_main(in: VsOut) -> @location(0) vec4<f32> {
    let c = textureSample(tex, tex_sampler, in.uv) * draw.color;
    switch draw.alpha_test.x {
        case 1u: {
            if c.a <= 0.0 {
                discard;
            }
        }
        case 2u: {
            if c.a >= 0.5 {
                discard;
            }
        }
        case 3u: {
            if c.a < 0.5 {
                discard;
            }
        }
        default: {}
    }
    let a = select(c.a, 1.0, draw.alpha_test.y != 0u);
    return vec4<f32>(c.rgb, a);
}
