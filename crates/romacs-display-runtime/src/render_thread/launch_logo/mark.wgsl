// The logo's mark as a lit object: the R and its crescent extruded into a
// slab with rounded edges, ray marched through the distance field in
// iChannel0 (field.wgsl), the edges gilded, between two ribbons.
//
// Ideas, not code: extruded and rounded distance fields after Inigo
// Quilez's distance-function notes (iquilezles.org/articles/distfunctions).
//
// Uniforms (mark.rs SurfaceValues): u0 yaw and u1 pitch in degrees, u2 the
// light cycle's phase in [0, 1), u3 the margin around the mark in logical
// pixels, u4.x the key light as 0xRRGGBB (the theme's `romacs-landing-mark',
// mark.rs key_light), u4.y the ribbons' accent as 0xRRGGBB. Rust prepends
// FIELD_HALF and MARK_HALF.  The output is premultiplied.

const FIELD_RANGE: f32 = 0.35;
const DEPTH: f32 = 0.14;
const ROUND: f32 = 0.022;
const CAMERA: f32 = 7.0;
const STEPS: i32 = 48;

const RED: vec3<f32> = vec3<f32>(0.48, 0.006, 0.027);
const BLUE: vec3<f32> = vec3<f32>(0.004, 0.22, 1.0);

fn unpack_rgb(k: u32) -> vec3<f32> {
    return vec3<f32>(f32((k >> 16u) & 255u), f32((k >> 8u) & 255u), f32(k & 255u)) / 255.0;
}

fn key_light() -> vec3<f32> {
    return unpack_rgb(u32(u_u4().x));
}

struct Field {
    d: f32,
    n: vec2<f32>,
    m: f32,
}

fn field(p: vec2<f32>) -> Field {
    let uv = vec2<f32>(p.x / FIELD_HALF.x, -p.y / FIELD_HALF.y) * 0.5 + 0.5;
    let t = textureSampleLevel(iChannel0, iChannel0Sampler, uv, 0.0);
    let n = t.gb * 2.0 - 1.0;
    let packed = t.r * 2.0 - 1.0;
    let distance = FIELD_RANGE * packed / (4.0 - 3.0 * abs(packed));
    return Field(distance, n / max(length(n), 1e-4), t.a);
}

// Object to view: yaw about y, then pitch about x.
fn turn(v: vec3<f32>, yaw: f32, pitch: f32) -> vec3<f32> {
    let a = vec3<f32>(cos(yaw) * v.x + sin(yaw) * v.z, v.y, -sin(yaw) * v.x + cos(yaw) * v.z);
    return vec3<f32>(a.x, cos(pitch) * a.y - sin(pitch) * a.z, sin(pitch) * a.y + cos(pitch) * a.z);
}

fn unturn(v: vec3<f32>, yaw: f32, pitch: f32) -> vec3<f32> {
    let a = vec3<f32>(v.x, cos(pitch) * v.y + sin(pitch) * v.z, -sin(pitch) * v.y + cos(pitch) * v.z);
    return vec3<f32>(cos(yaw) * a.x - sin(yaw) * a.z, a.y, sin(yaw) * a.x + cos(yaw) * a.z);
}

// The slab of half depth h whose edges are rounded by r: the field eroded by
// r, extruded, then grown by r.
fn profile(f: Field, z: f32, h: f32, r: f32) -> vec2<f32> {
    // The thin glass inlay sits flush with the front. A deep side wall
    // would project past its pointed ends when the mark turns.
    let depth = mix(h, min(h, 0.012), f.m);
    return vec2<f32>(f.d + r, abs(z - (h - depth)) - depth + r);
}

fn body(p: vec3<f32>, h: f32, r: f32) -> f32 {
    let w = profile(field(p.xy), p.z, h, r);
    return min(max(w.x, w.y), 0.0) + length(max(w, vec2<f32>(0.0))) - r;
}

fn gaussian(x: f32) -> f32 {
    return exp(-x * x);
}

// Shape the studio reflections along the calligraphic strokes in object
// space. The reflected view slides them over the enamel as the R turns.
fn enamel(p: vec2<f32>, ray: vec3<f32>, depth: f32) -> vec3<f32> {
    let x = p.x + 0.095 * ray.x;
    let y = p.y + 0.075 * ray.y;
    let shoulder = y - 0.936 + 0.23 * (x - 0.04) * (x - 0.04);
    let crown = gaussian(shoulder * 28.0) * gaussian((x + 0.04) * 1.65);
    let stem = x + 0.58 - 0.23 * y - 0.12 * y * y;
    let pen = gaussian(stem * 18.0) * gaussian((y - 0.13) * 2.2);
    let foot = y + 0.88 - 0.87 * (x - 0.86) * (x - 0.86);
    let kick = gaussian(foot * 19.0) * gaussian((x - 0.44) * 3.8);
    let flash = gaussian((depth - 0.04) * 108.0);
    let serif = gaussian((p.y - 0.818 - 0.1 * x) * 47.0) * gaussian((x + 0.58) * 7.0);
    let line = serif + crown + 0.99 * pen + kick + 0.27 * flash * (1.0 - smoothstep(0.0, 0.6, y));
    let rim = gaussian((depth - 0.048) * 34.0);
    let bounce = 0.091 + 0.23 * rim + 0.15 * gaussian((p.y - p.x - 0.15) * 2.7);
    return RED * bounce + vec3<f32>(0.72, 0.014, 0.042) * line
        + key_light() * (0.52 * pow(min(line, 1.0), 12.0));
}

fn sapphire(p: vec2<f32>, ray: vec3<f32>, depth: f32) -> vec3<f32> {
    let y = p.y + 0.054 * ray.y;
    let lens = smoothstep(0.0, 0.061, depth);
    let x = p.x + 0.12 * ray.x;
    let sky = gaussian((y + 0.38 * x - 0.745) * 24.0);
    let caustic = gaussian((y - 0.56 * x - 0.069) * 16.0);
    let rim = gaussian((depth - 0.011) * 110.0);
    return vec3<f32>(0.001, 0.004, 0.047) + BLUE * (0.11 * rim + 0.11 * lens + sky + caustic)
        + vec3<f32>(0.65, 0.91, 1.0) * pow(sky, 6.0) * lens
        + vec3<f32>(0.01, 0.86, 1.0) * caustic * (0.04 + lens * lens);
}

// Alternate dark and bright studio reflections across the narrow setting.
fn gold(p: vec2<f32>, ray: vec3<f32>, depth: f32) -> vec3<f32> {
    let band = 0.6 * ray.x + ray.y + 1.7 * p.y - p.x;
    let glint = gaussian((abs(band) - 0.68) * 5.0);
    let lip = gaussian((depth - 0.013) * 250.0);
    return vec3<f32>(1.0, 0.39, 0.092) * (0.09 + 0.36 * abs(sin(3.0 * band)) + 0.88 * glint)
        + vec3<f32>(1.0, 0.75, 0.38) * (glint * glint + 0.48 * lip);
}

fn shade(p: vec3<f32>, h: f32, r: f32, eye: vec3<f32>, yaw: f32, pitch: f32, pixel: f32) -> vec3<f32> {
    let f = field(p.xy);
    let w = profile(f, p.z, h, r);
    var g = vec2<f32>(0.0, 1.0);
    if w.x > 0.0 && w.y > 0.0 {
        g = normalize(w);
    } else if w.x > w.y {
        g = vec2<f32>(1.0, 0.0);
    }
    let side = select(-1.0, 1.0, p.z >= 0.0);
    let depth = max(0.0, -f.d);
    let ray = reflect(-eye, turn(vec3<f32>(0.0, 0.0, 1.0), yaw, pitch));
    let bevel = turn(normalize(vec3<f32>(f.n * g.x, side * g.y)), yaw, pitch);
    let metal = gold(p.xy, reflect(-eye, bevel), depth);
    let setting = 1.0 - smoothstep(0.018 - pixel, 0.018 + pixel, depth);
    let ruby = mix(enamel(p.xy, ray, depth) * (0.32 + 0.68 * g.y), metal, setting);
    return mix(ruby, sapphire(p.xy, ray, depth), f.m);
}

fn tone(c: vec3<f32>) -> vec3<f32> {
    return clamp(c * (2.51 * c + 0.03) / (c * (2.43 * c + 0.59) + 0.14), vec3<f32>(0.0), vec3<f32>(1.0));
}

fn over(top: vec4<f32>, under: vec4<f32>) -> vec4<f32> {
    return top + under * (1.0 - top.a);
}

// A twist of fine fibres. Project the bundle into one sine grating so
// strand count costs no extra samples. Fade the grating near crossings.
fn fibres(y: f32, width: f32, pulse: f32, pixel: f32) -> f32 {
    let v = y / width;
    let edge = abs(y) - width;
    let strands = 0.5 + 0.5 * cos(v * 31.41593);
    let woven = strands * strands * smoothstep(7.0, 29.0, width / pixel);
    let veil = (1.0 - smoothstep(0.5, 1.0, abs(v))) * (0.09 + 0.3 * woven);
    let thread = 1.0 / (1.0 + pow(abs(edge) / (pixel * 1.25), 2.0));
    let shine = 0.25 * exp(-abs(edge) * 38.0);
    return (veil + thread * 0.65 + shine) * (0.55 + pulse);
}

// The two wings draw out of the mark in opposite directions. The crest
// carries a glint across the weave once per cycle of the existing light.
fn ribbons(p: vec2<f32>, pixel: f32, phase: f32, extent: vec2<f32>, ink: vec3<f32>) -> vec4<f32> {
    let x = abs(p.x);
    let mask = smoothstep(0.32, 1.04, x) *
        (1.0 - smoothstep(extent.x * 0.68, extent.x, x)) *
        (1.0 - smoothstep(0.88, 1.23, abs(p.y)));
    if mask <= 0.0 { return vec4<f32>(0.0); }
    let time = phase * 6.2831853;
    let a = p.x * 2.32 - 0.55 * sin(time);
    let b = p.x * 1.8 + 0.7 * cos(time);
    let pulse = pow(0.5 + 0.5 * cos(2.4 * x - time), 7.0);
    let y = p.y - 0.36 * sin(a) - 0.12 * sin(b + time);
    let z = p.y + 0.33 * sin(b) + 0.18 * cos(a - time);
    let front = fibres(y, length(vec2<f32>(0.028, 0.28 * sin(a + 0.4))), pulse, pixel);
    let back = fibres(z, length(vec2<f32>(0.023, 0.23 * cos(b))), 0.55 * (1.0 - pulse), pixel);
    let hot = mix(ink, vec3<f32>(1.0), 0.55 * pulse);
    let cool = mix(ink, BLUE, 0.78);
    let intensity = front + back * 0.73;
    let colour = (front * hot + back * 0.73 * cool) / max(intensity, 1e-4);
    let alpha = mask * min(1.0, intensity) * mix(0.82, 1.0, smoothstep(0.8, 1.75, x));
    return vec4<f32>(colour * alpha * smoothstep(0.0, 0.055, alpha), alpha);
}

fn mainImage(fragCoord: vec2<f32>) -> vec4<f32> {
    let scale = max(u.iResolution.z, 1e-3);
    let size = u.iResolution.xy / scale;
    let q = vec2<f32>(fragCoord.x, u.iResolution.y - fragCoord.y) / scale;
    let k = (size.y - 2.0 * u_u3()) * 0.5;
    let s = vec2<f32>(q.x - size.x * 0.5, size.y * 0.5 - q.y) / k;
    let pixel = 1.0 / (k * scale);
    let yaw = radians(u_u0());
    let pitch = radians(u_u1());
    let h = 0.5 * DEPTH + 0.004;
    let eye_ray = normalize(vec3<f32>(s, -CAMERA));
    let origin = unturn(vec3<f32>(0.0, 0.0, CAMERA), yaw, pitch);
    let ray = unturn(eye_ray, yaw, pitch);
    let front = origin + ray * ((h - origin.z) / ray.z);
    let near = field(front.xy);
    let r = min(mix(ROUND, 0.010, near.m), h);

    let accent = unpack_rgb(u32(u_u4().y));
    let ink = accent / max(max(accent.r, max(accent.g, accent.b)), 0.4);
    let out = 0.62 * ribbons(s, pixel, fract(u_u2()), size / (2.0 * k), ink);

    // The solid: march the slab within its bounds.
    let bound = vec3<f32>(MARK_HALF.x + 0.06, MARK_HALF.y + 0.06, h + 0.01);
    let safe = select(ray, vec3<f32>(1e-6), abs(ray) < vec3<f32>(1e-6));
    let t_a = (-bound - origin) / safe;
    let t_b = (bound - origin) / safe;
    let t_near = max(max(min(t_a.x, t_b.x), min(t_a.y, t_b.y)), min(t_a.z, t_b.z));
    let t_far = min(min(max(t_a.x, t_b.x), max(t_a.y, t_b.y)), max(t_a.z, t_b.z));
    // Across the slab the ray moves this far in its plane; the field is
    // a distance, so a ray that starts farther from the mark misses it.
    let across = 2.0 * h * length(ray.xy) / max(abs(ray.z), 1e-3);
    if t_far <= max(t_near, 0.0) || near.d >= across + 2.0 * pixel { return out; }
    var t = max(t_near, 0.0);
    var closest = 1e9;
    var closest_t = t;
    var hit = false;
    for (var i = 0; i < STEPS; i++) {
        let d = body(origin + ray * t, h, r);
        if d < closest {
            closest = d;
            closest_t = t;
        }
        if d < 0.25 * pixel {
            hit = true;
            break;
        }
        t += max(d * 0.9, 0.3 * pixel);
        if t > t_far { break; }
    }
    let cover = 1.0 - smoothstep(0.25 * pixel, 1.65 * pixel, closest);
    if cover <= 0.0 { return out; }
    let p = origin + ray * select(closest_t, t, hit);
    let lit = shade(p, h, r, -eye_ray, yaw, pitch, pixel);
    return over(vec4<f32>(tone(lit) * cover, cover), out);
}
