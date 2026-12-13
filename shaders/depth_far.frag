#version 450

// Verkleinert die Tiefe der Szene auf das Tiefenbild der Verdeckungsprüfung (src/scene/occlusion.f90): je Feld die
// fernste Tiefe aller Bildpunkte, die es berührt, samt einem Bildpunkt Rand. Nur für Messungen; im gewöhnlichen
// Lauf wird dieser Shader nie geladen.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D depth_map;

// Größe des Ziels; dieselben Zahlen wie DEPTH_COLUMNS und DEPTH_ROWS in occlusion.f90.
const ivec2 FIELDS = ivec2(256, 144);

void main() {
    ivec2 full = textureSize(depth_map, 0);
    ivec2 field = clamp(ivec2(gl_FragCoord.xy), ivec2(0), FIELDS - 1);
    // Die Bildpunkte des Felds, nach außen gerundet und um einen erweitert: lieber einen zu viel als einen zu wenig.
    ivec2 first = max(field * full / FIELDS - 1, ivec2(0));
    ivec2 last = min(((field + 1) * full + FIELDS - 1) / FIELDS, full - 1);
    float farthest = 0.0;
    for (int y = first.y; y <= last.y; y++) {
        for (int x = first.x; x <= last.x; x++) {
            farthest = max(farthest, texelFetch(depth_map, ivec2(x, y), 0).r);
        }
    }
    out_color = vec4(farthest, 0.0, 0.0, 1.0);
}
