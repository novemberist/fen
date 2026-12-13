#version 450

// Decals: Je Decal wird sein Quader gezeichnet (36 Eckpunkte ohne Vertex-Buffer); der Fragment-Shader legt das Bild
// auf, was von der Szene darin liegt. Die Daten jedes Decals stehen in einem Speicher-Buffer (Aufbau in
// src/scene/decals.f90).
layout(std430, set = 0, binding = 0) readonly buffer Decals {
    vec4 value[];
} decals;

layout(set = 1, binding = 0) uniform View {
    mat4 view_projection;
} view;

layout(location = 0) flat out int out_decal;

// Ecken des Einheitswürfels und seine zwölf Dreiecke, von außen gegen den Uhrzeigersinn.
const vec3 CORNERS[8] = vec3[](vec3(-0.5, -0.5, -0.5), vec3(0.5, -0.5, -0.5), vec3(0.5, 0.5, -0.5), vec3(-0.5, 0.5, -0.5),
                               vec3(-0.5, -0.5, 0.5), vec3(0.5, -0.5, 0.5), vec3(0.5, 0.5, 0.5), vec3(-0.5, 0.5, 0.5));
const int FACES[36] = int[](4, 5, 6, 4, 6, 7,   1, 0, 3, 1, 3, 2,   5, 1, 2, 5, 2, 6,
                            0, 4, 7, 0, 7, 3,   7, 6, 2, 7, 2, 3,   0, 1, 5, 0, 5, 4);

void main() {
    int decal = gl_InstanceIndex;
    vec4 corner = vec4(CORNERS[FACES[gl_VertexIndex]], 1.0);
    vec3 world = vec3(dot(decals.value[decal * 8 + 3], corner), dot(decals.value[decal * 8 + 4], corner),
                      dot(decals.value[decal * 8 + 5], corner));
    out_decal = decal;
    gl_Position = view.view_projection * vec4(world, 1.0);
}
