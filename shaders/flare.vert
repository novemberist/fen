#version 450

// Gezielte Flares: ein Element als Rechteck, ohne Vertex-Buffer. Exemplar i ist Element i der
// Liste des Bildes (src/render/flares.f90, post.f90); sechs Eckpunkte je Rechteck. Die Sichtbarkeit seiner Quelle
// liest der Eckpunkt aus dem Bild des Sichtbarkeitsdurchgangs: Bei 0 fällt das Rechteck zu einem Punkt zusammen und
// kostet keine Bildpunkte.
layout(location = 0) out vec2 out_local;
layout(location = 1) flat out vec4 out_color;      // rgb Helligkeit mal Sichtbarkeit, a Art des Elements

layout(set = 0, binding = 0) uniform sampler2D visibility;

const int FLARE_DRAWS = 256;

layout(set = 1, binding = 0) uniform Elements {
    // je Element zwei Vierer: xy Mitte im Bild (−1..1, y oben), zw halbe Größe; rgb Helligkeit, a Art + 8 · Quelle
    vec4 element[2 * FLARE_DRAWS];
} elements;

void main() {
    int i = gl_InstanceIndex;
    vec4 place = elements.element[2 * i];
    vec4 look = elements.element[2 * i + 1];
    int code = int(look.a + 0.5);
    float seen = texelFetch(visibility, ivec2(code / 8, 0), 0).r;
    // Zwei Dreiecke: (0,1,2) und (2,1,3) über die Ecken −1/1.
    const vec2 corners[6] = vec2[6](vec2(-1.0, -1.0), vec2(1.0, -1.0), vec2(-1.0, 1.0),
                                    vec2(-1.0, 1.0), vec2(1.0, -1.0), vec2(1.0, 1.0));
    vec2 corner = corners[gl_VertexIndex % 6];
    out_local = corner;
    out_color = vec4(look.rgb * seen, float(code % 8));
    if (seen <= 0.0) corner = vec2(0.0);
    gl_Position = vec4(place.xy + corner * place.zw, 0.0, 1.0);
}
