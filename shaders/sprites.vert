#version 450

// Partikel als Scheibchen, die zur Kamera zeigen: sechs Eckpunkte je Partikel, ohne Vertex-Buffer. Die Daten jedes
// Partikels stehen in einem Speicher-Buffer (Aufbau in src/scene/effects.f90): Ort und Größe, Farbe, Streckung
// entlang der Bewegung und Eigenleuchten.
layout(std430, set = 0, binding = 0) readonly buffer Sprites {
    vec4 value[];
} sprites;

layout(set = 1, binding = 0) uniform View {
    mat4 view_projection;
    vec4 right;         // Richtung nach rechts im Bild
    vec4 up;            // Richtung nach oben im Bild
    vec4 eye;
} view;

layout(location = 0) out vec2 out_corner;
layout(location = 1) out vec4 out_color;
layout(location = 2) out float out_glow;
layout(location = 3) out vec3 out_position;
layout(location = 4) flat out float out_shape;

const vec2 CORNERS[6] = vec2[](vec2(-1.0, -1.0), vec2(1.0, -1.0), vec2(1.0, 1.0),
                               vec2(-1.0, -1.0), vec2(1.0, 1.0), vec2(-1.0, 1.0));

void main() {
    int particle = gl_VertexIndex / 6;
    vec2 corner = CORNERS[gl_VertexIndex % 6];
    vec4 place = sprites.value[particle * 3];
    vec4 extra = sprites.value[particle * 3 + 2];
    float size = place.w;
    vec3 across = view.right.xyz;
    vec3 along = view.up.xyz;
    float reach = length(extra.xyz);
    // Hinter dem Eigenleuchten (0 bis 1) steht in Zweierschritten die Gestalt: 1 liegt flach, 2 flach als Ring,
    // 3 ein Bild zur Kamera, 4 ein Bild flach (wie SHAPE_* in src/scene/effects.f90).
    float shape = floor(extra.w * 0.5);
    if (shape == 1.0 || shape == 2.0 || shape == 4.0) {
        across = vec3(1.0, 0.0, 0.0);
        along = vec3(0.0, 0.0, 1.0);
    } else if (reach > 1e-4) {
        // Gestreckt: längs der Bewegung, quer dazu so, dass die schmale Seite zur Kamera zeigt.
        along = extra.xyz / reach;
        across = normalize(cross(along, view.eye.xyz - place.xyz));
        corner.y *= 1.0 + reach / max(size, 1e-4);
    }
    vec3 position = place.xyz + 0.5 * size * (corner.x * across + corner.y * along);
    out_corner = CORNERS[gl_VertexIndex % 6];
    out_color = sprites.value[particle * 3 + 1];
    out_glow = extra.w - 2.0 * shape;
    out_shape = shape;
    out_position = position;
    gl_Position = view.view_projection * vec4(position, 1.0);
}
