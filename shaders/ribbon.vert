#version 450

// Bänder: je Band sechs Eckpunkte ohne Vertex-Buffer. Die Bänder des Bildes stehen in einem Speicher-Buffer
// (src/scene/ribbons.f90, RIBBON_FLOATS = 12): a und halbe Breite, b und 0, Farbe mal Deckkraft und Deckkraft. Das Band
// dreht sich um seine Längsachse zur Kamera: Die Breite liegt senkrecht zur Strecke und zur Richtung zur Kamera. Diese
// Richtung ist an beiden Enden dieselbe Normale (cross(b - a, auge - a) = cross(b - a, auge - b)), das Band also eben.
// Liegt die Kamera auf der Geraden, steht die Breite senkrecht zu oben im Bild (das Band ist dann ein Punkt oder fällt
// weg).
layout(std430, set = 0, binding = 0) readonly buffer Bands {
    vec4 value[];
} ribbons;

layout(set = 1, binding = 0) uniform View {
    mat4 view_projection;
    vec4 eye;   // Ort der Kamera mit w 1; orthografisch die Richtung zur Kamera mit w 0
    vec4 up;    // oben im Bild (nur für den Fall auf der Geraden)
} view;

layout(location = 0) flat out vec4 out_color;

// Ende (0 a, 1 b) und Seite (-1, +1) der sechs Ecken: zwei Dreiecke.
const vec2 CORNERS[6] = vec2[](vec2(0.0, -1.0), vec2(1.0, -1.0), vec2(1.0, 1.0),
                               vec2(0.0, -1.0), vec2(1.0, 1.0), vec2(0.0, 1.0));

void main() {
    int ribbon = gl_VertexIndex / 6;
    vec2 corner = CORNERS[gl_VertexIndex % 6];
    vec4 head = ribbons.value[ribbon * 3];
    vec4 tail = ribbons.value[ribbon * 3 + 1];
    out_color = ribbons.value[ribbon * 3 + 2];
    vec3 along = tail.xyz - head.xyz;
    vec3 toward = view.eye.xyz - head.xyz * view.eye.w;
    vec3 side = cross(along, toward);
    float room = length(along) * length(toward);
    if (length(side) <= 1.0e-6 * room) side = cross(along, view.up.xyz);
    float size = length(side);
    side = size > 0.0 ? side / size : vec3(0.0);
    vec3 position = mix(head.xyz, tail.xyz, corner.x) + side * (corner.y * head.w);
    gl_Position = view.view_projection * vec4(position, 1.0);
}
