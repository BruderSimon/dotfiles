// Lorenz attractor wallpaper (Shadertoy style, two passes)

const float SIGMA = 10.0, RHO = 28.0, BETA = 8.0 / 3.0;
const float DT    = 0.005;   // integration step
const int   STEPS = 8;       // steps per frame (speed)
const float FADE  = 0.997;   // closer to 1.0 = longer trail
const float WIDTH = 2.0;     // line width in pixels

// Buffer A
vec2 project(vec3 p) { return vec2(p.x, p.z - 25.0) / 60.0; }

float segment(vec2 p, vec2 a, vec2 b) {
    vec2 d = b - a;
    float h = clamp(dot(p - a, d) / max(dot(d, d), 1e-8), 0.0, 1.0);
    return length(p - a - h * d);
}

void mainImage(out vec4 O, in vec2 F) {
    // pixel (0,0) stores the current position; w marks it as initialised
    vec4 s = texelFetch(iChannel0, ivec2(0), 0);
    bool reset = iFrame == 0 || s.w < 0.5;
    vec3 p = reset ? vec3(0.1, 0.0, 25.0) : s.xyz;

    vec2 uv = (F - 0.5 * iResolution.xy) / iResolution.y;
    float d = 1e9;
    for (int i = 0; i < STEPS; i++) {
        vec3 q = p;
        p += DT * vec3(SIGMA * (p.y - p.x),
                       p.x * (RHO - p.z) - p.y,
                       p.x * p.y - BETA * p.z);
        d = min(d, segment(uv, project(q), project(p)));
    }

    if (ivec2(F) == ivec2(0)) { O = vec4(p, 1.0); return; }

    float old  = reset ? 0.0 : texelFetch(iChannel0, ivec2(F), 0).x * FADE;
    float line = 1.0 - smoothstep(0.0, WIDTH / iResolution.y, d);
    O = vec4(max(old, line), 0.0, 0.0, 1.0);
}

// Image
void mainImage(out vec4 O, in vec2 F) {
    float t = ivec2(F) == ivec2(0) ? 0.0 : texelFetch(iChannel0, ivec2(F), 0).x;
    vec3 bg  = vec3(0.02, 0.02, 0.05);
    vec3 col = mix(vec3(0.62, 0.25, 0.75), vec3(0.48, 0.3, 0.73), t * t);
    O = vec4(mix(bg, col, sqrt(t)), 1.0);
}
