// SPDX-License-Identifier: MIT

import bevy_sprite_render::mesh2d::vertex_output::VertexOutput;

@group(2) @binding(0)
var<uniform> color: vec4<f32>;
@group(2) @binding(1)
var<uniform> shape: vec4<f32>;
@group(2) @binding(2)
var<uniform> verts: array<vec4<f32>, 6>;

fn sd_pie(p: vec2<f32>, r: f32, half_angle: f32) -> f32 {
    let c = vec2<f32>(sin(half_angle), cos(half_angle));
    let q = vec2<f32>(abs(p.x), p.y);
    let l = length(q) - r;
    let m = length(q - c * clamp(dot(q, c), 0.0, r));
    return max(l, m * sign(c.y * q.x - c.x * q.y));
}

fn sd_polygon(p: vec2<f32>, n: i32) -> f32 {
    var d = dot(p - verts[0].xy, p - verts[0].xy);
    var s = 1.0;
    var j = n - 1;
    for (var i = 0; i < n; i++) {
        let vi = verts[i].xy;
        let vj = verts[j].xy;
        let e = vj - vi;
        let w = p - vi;
        let b = w - e * clamp(dot(w, e) / dot(e, e), 0.0, 1.0);
        d = min(d, dot(b, b));
        let c = vec3<bool>(p.y >= vi.y, vj.y > p.y, e.x * w.y > e.y * w.x);
        if all(c) || all(!c) {
            s = -s;
        }
        j = i;
    }
    return s * sqrt(d);
}

@fragment
fn fragment(in: VertexOutput) -> @location(0) vec4<f32> {
    let p = (in.uv - vec2<f32>(0.5)) * vec2<f32>(shape.x, -shape.x);
    let n = i32(shape.y);
    var d: f32;
    if n == 0 {
        d = sd_pie(p, shape.z, shape.w);
    } else {
        d = sd_polygon(p, n);
    }
    let coverage = clamp(0.5 - d / fwidth(d), 0.0, 1.0);
    return vec4<f32>(color.rgb, color.a * coverage);
}
