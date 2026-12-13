#version 450

// Welttext: je Zeichen sechs Eckpunkte ohne Vertex-Buffer wie bei Partikeln.
// Die Zeichen aller Texte stehen in einem Speicher-Buffer (src/scene/world_texts.f90, WORLD_GLYPH_FLOATS = 8): das
// Rechteck in Zeilenhöhen (links, unten, rechts, oben; y nach oben) und sein Ausschnitt der SDF-Seite (links, oben,
// rechts, unten). Ort und Achsen des Texts kommen je Aufruf (Block Place); die Achsen tragen schon die Größe.
// In fester Bildgröße (origin.w = 1) sind die Achsen in Bildpunkten des Bilds: Die Ecken liegen dann im
// Bildraum um den abgebildeten Ort, alle in dessen Tiefe, parallel zu den Kanten des Bilds.
layout(std430, set = 0, binding = 0) readonly buffer Glyphs {
    vec4 value[];
} glyphs;

layout(set = 1, binding = 0) uniform View {
    mat4 view_projection;
    vec4 pixel;   // Bildraum je Bildpunkt: 2/Breite, 2/Höhe des Ziels
} view;

layout(set = 1, binding = 1) uniform Place {
    vec4 origin;
    vec4 right;
    vec4 up;
} place;

layout(location = 0) out vec2 out_uv;
layout(location = 1) out vec3 out_position;

const vec2 CORNERS[6] = vec2[](vec2(0.0, 0.0), vec2(1.0, 0.0), vec2(1.0, 1.0),
                               vec2(0.0, 0.0), vec2(1.0, 1.0), vec2(0.0, 1.0));

void main() {
    int glyph = gl_VertexIndex / 6;
    vec2 corner = CORNERS[gl_VertexIndex % 6];
    vec4 rect = glyphs.value[glyph * 2];
    vec4 uv = glyphs.value[glyph * 2 + 1];
    vec2 local = mix(rect.xy, rect.zw, corner);
    // Oben im Rechteck ist oben im Ausschnitt (v wächst nach unten).
    out_uv = vec2(mix(uv.x, uv.z, corner.x), mix(uv.w, uv.y, corner.y));
    if (place.origin.w > 0.5) {
        vec4 center = view.view_projection * vec4(place.origin.xyz, 1.0);
        vec2 offset = (local.x * place.right.xy + local.y * place.up.xy) * view.pixel.xy;
        out_position = place.origin.xyz;
        gl_Position = center + vec4(offset * center.w, 0.0, 0.0);
    } else {
        vec3 position = place.origin.xyz + local.x * place.right.xyz + local.y * place.up.xyz;
        out_position = position;
        gl_Position = view.view_projection * vec4(position, 1.0);
    }
}
