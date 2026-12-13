#version 450

// Dauerblendung: legt den Schleier aus seinem eigenen Ziel (Viertel der Szene, glare.frag) weich
// vergrößert additiv ins Optikziel der Flares (halbe Szene). Der Schleier ist glatt; so kostet er ein Viertel.
// Bilinear von Hand aus vier Punkten des Ziels in voller Genauigkeit (RGBA32F, nicht überall linear filterbar).
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D glare;

void main() {
    ivec2 size = textureSize(glare, 0);
    // Mitte dieses Bildpunkts im Raster des Schleiers (halb so groß), dessen Mitten bei k + 0,5 liegen.
    vec2 at = vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5) * vec2(size) - 0.5;
    vec2 base = floor(at);
    vec2 t = at - base;
    ivec2 low = clamp(ivec2(base), ivec2(0), size - 1);
    ivec2 high = clamp(ivec2(base) + 1, ivec2(0), size - 1);
    vec3 a = texelFetch(glare, ivec2(low.x, low.y), 0).rgb;
    vec3 b = texelFetch(glare, ivec2(high.x, low.y), 0).rgb;
    vec3 c = texelFetch(glare, ivec2(low.x, high.y), 0).rgb;
    vec3 d = texelFetch(glare, ivec2(high.x, high.y), 0).rgb;
    out_color = vec4(mix(mix(a, b, t.x), mix(c, d, t.x), t.y), 1.0);
}
