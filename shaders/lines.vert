#version 450

// Linien zum Hinsehen beim Entwickeln: zwei Eckpunkte je Strecke, ohne Vertex-Buffer. Die Strecken stehen in einem
// Speicher-Buffer (Aufbau in src/scene/debug_lines.f90): Anfang, Ende, Farbe mit Deckkraft.
layout(std430, set = 0, binding = 0) readonly buffer Lines {
    vec4 value[];
} lines;

layout(set = 1, binding = 0) uniform View {
    mat4 view_projection;
    vec4 eye;           // Ort der Kamera; w: Faktor für die Deckkraft (verdeckte Teile zeichnen blasser)
} view;

layout(location = 0) out vec4 out_color;

// Um diesen Anteil ihrer Entfernung rückt jede Strecke auf die Kamera zu: Sie bleibt am selben Bildpunkt, liegt aber
// knapp vor der Fläche, auf der sie liegt, statt mit ihr um die Tiefe zu streiten.
const float LIFT = 0.003;

void main() {
    int line = gl_VertexIndex / 2;
    vec3 place = lines.value[line * 3 + gl_VertexIndex % 2].xyz;
    place += (view.eye.xyz - place) * LIFT;
    out_color = lines.value[line * 3 + 2];
    out_color.a *= view.eye.w;
    gl_Position = view.view_projection * vec4(place, 1.0);
}
