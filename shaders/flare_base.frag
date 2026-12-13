#version 450

// Gezielte Flares: Grundlage des Optikziels. Es trägt das Leuchten schon mit seiner Stärke
// (Stärke/5 · B, mit Linsendreck dessen Ergebnis), damit die Tonwertkurve es mit Faktor 1 liest und die Elemente
// danach addiert werden können, ohne von der Stärke des Leuchtens abzuhängen. Ohne Leuchten ist der Faktor 0.
// Quelle und Ziel haben dieselbe Größe; gelesen wird Punkt für Punkt.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D glow;

layout(set = 3, binding = 0) uniform Base {
    vec4 settings;      // x Faktor des Leuchtens (Stärke/5 oder 0)
} base;

void main() {
    out_color = vec4(texelFetch(glow, ivec2(gl_FragCoord.xy), 0).rgb * base.settings.x, 1.0);
}
