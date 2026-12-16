vec2 proj(vec3 p) { return vec2(p.x, p.z - 25.0) / 60.0; }

float seg(vec2 p, vec2 a, vec2 b) {
    vec2 d = b - a;
    float h = clamp(dot(p - a, d) / max(dot(d, d), 1e-8), 0.0, 1.0);
    return length(p - a - h * d);
}

void mainImage(out vec4 O, in vec2 F) {
    vec4 s = texelFetch(iChannel0, ivec2(0), 0);
    if (iFrame == 0 || s.w < 0.5) s = vec4(0.1, 0.0, 25.0, 1.0);

    vec3 p = s.xyz;
    vec2 uv = (F - 0.5 * iResolution.xy) / iResolution.y;
    float d = 1e9;

    for (int i = 0; i < 8; i++) {
        vec3 q = p;
        p += 0.005 * vec3(10.0 * (p.y - p.x),
                          p.x * (28.0 - p.z) - p.y,
                          p.x * p.y - 8.0 / 3.0 * p.z);
        d = min(d, seg(uv, proj(q), proj(p)));
    }

    if (ivec2(F) == ivec2(0)) { O = vec4(p, 1.0); return; }

    float trail = iFrame == 0 ? 0.0 : texelFetch(iChannel0, ivec2(F), 0).x * 0.995;
    trail = max(trail, 1.0 - smoothstep(0.0, 2.0 / iResolution.y, d));
    O = vec4(trail, 0.0, 0.0, 1.0);
}
