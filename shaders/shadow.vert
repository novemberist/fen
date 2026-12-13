#version 450

// Tiefen-Durchgang für die Schattenkarte: dieselben Eckpunkte wie beim Zeichnen, aus Sicht der Sonne. build.sh übersetzt
// ihn auch mit -DSKINNED, -DCUTOUT (-DMATERIAL_UVS) und mit -DSHADOW_PROGRAM (starr und mit Haut) für das Programm
// der Maske.
layout(location = 0) in vec3 in_position;
layout(location = 3) in uint in_entity;
#ifdef CUTOUT
// Ausgestanzte Materialien: Der Fragment-Shader liest die Deckkraft aus dem Bild.
layout(location = 2) in vec2 in_uv;
layout(location = 0) out vec2 out_uv;
#endif
#ifdef SHADOW_PROGRAM
// Programm der Maske im Schatten (shadow_mask.frag): dieselben Eingaben wie das Farbprogramm im Bild
// (mesh.vert mit UV_PROGRAMS), ohne Wiegen. Für map k die UV der Materialkarten.
// Gewichtete Hautnormalen wie mesh.vert mit SKIN_NORMALS_WEIGHTED, hier über shape.skin_world.y, und
// die Eckpunktprogramme des Teils mit dem Interpreter wie mesh.vert (UV_PROGRAMS), Parameter je Exemplar.
#define MATERIAL_UVS
layout(location = 1) in vec3 in_normal;
layout(location = 2) in vec2 in_uv;
layout(location = 0) out vec2 out_uv;
layout(location = 1) out vec4 out_map_uv[3];
layout(location = 4) out vec4 out_program_layers;
layout(location = 5) out vec4 out_program_color;
layout(location = 6) out vec3 out_program_normal;
layout(location = 7) out vec3 out_program_object;
layout(location = 8) out vec3 out_position;
layout(location = 9) out vec3 out_normal;
layout(location = 10) out vec4 out_vertex_color;
// Nummer des Exemplars für die Parameter je Exemplar (shadow_mask.frag).
layout(location = 11) flat out uint out_instance;
// Ergebnisse der Eckpunktprogramme (wie mesh.vert).
layout(location = 12) out vec4 out_program_vertex[4];
#endif
#ifdef SKINNED
layout(location = 4) in vec4 in_joints;
layout(location = 5) in vec4 in_weights;
#endif

layout(std430, set = 0, binding = 0) readonly buffer Transforms {
    mat4 model[];
} transforms;

layout(set = 1, binding = 0) uniform Light {
    mat4 light_view_projection;
} light;

#include "morph.glsl"

#ifdef SHADOW_PROGRAM
// Wie mesh.vert hinter Transforms/Extras und Light/Morph: Vorrat, Parameter je Exemplar (shadow_mask.frag) und UvDraw
// der Eckpunktstufe; screen.zw tragen die erste Zeile der Parameter und das erste Exemplar des Auftrags (Bits).
layout(std430, set = 0, binding = 2) readonly buffer UvPrograms {
    uvec4 word[];
} uv_programs;

layout(std430, set = 0, binding = 3) readonly buffer ShadowParams {
    vec4 row[];
} shadow_params;

layout(set = 1, binding = 2) uniform UvDraw {
    uvec4 maps;
    vec4 clocks[3];
    uvec4 vertices;
    uvec4 color;
    vec4 params[4];
    vec4 dynamic[3];
    mat4 view_projection;
    vec4 projection;
    vec4 screen;
} uv_draw;

uvec4 uv_program_word(uint index) {
    return uv_programs.word[index];
}

float uv_program_clock(uint clock) {
    uint at = uint(bitCount(uv_draw.maps.w & 0xffffu & ((1u << clock) - 1u)));
    return uv_draw.clocks[at / 4u][at % 4u];
}

// Was es nur im Fragment gibt (Karten, Würfel, Szenentiefe), weist der Prüfer im Eckpunkt ab: nie gerufen.
vec4 uv_program_sample(uint map, vec2 at) {
    return vec4(0.0);
}

vec4 uv_program_map_texel(uint map) {
    return vec4(0.0);
}

uint shadow_param_row() {
    return 7u * (floatBitsToUint(uv_draw.screen.z) + uint(gl_InstanceIndex) - floatBitsToUint(uv_draw.screen.w));
}

vec4 uv_program_param(uint k) {
    return shadow_params.row[shadow_param_row() + (k & 3u)];
}

vec4 uv_program_dyn(uint k) {
    return shadow_params.row[shadow_param_row() + 4u + k % 3u];
}

vec4 uv_program_cube(uint slot, vec3 direction) {
    return vec4(0.0);
}

vec4 uv_program_cube_bias(uint slot, vec3 direction, float bias_value) {
    return vec4(0.0);
}

vec4 uv_program_scene_depth(vec2 at) {
    return vec4(0.0);
}

float uv_program_scene_distance() {
    return 0.0;
}

vec4 uv_program_attribute(uint k) {
    return program_attribute(k);
}

mat3 program_model = mat3(0.0);
mat3 program_skin = mat3(1.0);

#define UV_PROGRAM_SKIN_DIRECTION
vec4 uv_program_skin_direction(uint k) {
    vec3 source = program_attribute(k).xyz;
    precise vec3 direction;
    for (int row = 0; row < 3; row++) {
        precise float first = program_skin[0][row] * source.x;
        precise float second = program_skin[1][row] * source.y;
        precise float third = program_skin[2][row] * source.z;
        direction[row] = (first + second) + third;
    }
    return vec4(direction, 0.0);
}

mat3 uv_program_model() {
    return program_model;
}

#include "uv_program.glsl"

// Die Eckpunktprogramme wie run_vertex_programs in mesh.vert (Interpreter); die Blickrichtung ist im Schatten null wie
// im Fragment.
void run_vertex_programs(vec4 layers, vec4 color, vec3 normal, vec3 world, vec3 object, vec3 world_normal) {
    UvProgramInputs given;
    given.uv[0] = in_uv;
    given.uv[1] = layers.xy;
    given.uv[2] = layers.zw;
    given.color = color;
    given.normal = normal;
    given.view = vec3(0.0);
    given.vertex[0] = vec4(0.0);
    given.vertex[1] = vec4(0.0);
    given.vertex[2] = vec4(0.0);
    given.vertex[3] = vec4(0.0);
    given.vertex_bad = 0u;
    given.basis = mat3(0.0);
    given.basis_bad = false;
    given.base_color = vec4(0.0);
    given.clip = vec4(0.0);
    given.projection = vec4(0.0);
    given.scene_depth_bad = true;
    given.object = object;
    given.world = world;
    given.world_normal = world_normal;
    given.vertex_color = vertex_color();
    given.screen_uv = vec2(0.0);
    vec4 o0 = vec4(0.0), o1 = vec4(0.0), o2 = vec4(0.0), o3 = vec4(0.0);
    uint failed = 0u;
    for (uint k = 0u; k < 4u; k++) {
        uint slot = uv_draw.vertices[k];
        if (slot == 0u) continue;
        vec4 value;
        bool wrong;
        if (k > 0u && slot == uv_draw.vertices[0]) {
            value = o0;
            wrong = (failed & 1u) != 0u;
        } else if (k > 1u && slot == uv_draw.vertices[1]) {
            value = o1;
            wrong = (failed & 2u) != 0u;
        } else if (k > 2u && slot == uv_draw.vertices[2]) {
            value = o2;
            wrong = (failed & 4u) != 0u;
        } else {
            value = uv_program_run4(slot, given, wrong);
        }
        if (wrong) failed |= 1u << k;
        switch (k) {
        case 0u: o0 = value; break;
        case 1u: o1 = value; break;
        case 2u: o2 = value; break;
        default: o3 = value; break;
        }
    }
    out_program_vertex[0] = o0;
    out_program_vertex[1] = o1;
    out_program_vertex[2] = o2;
    out_program_vertex[3] = o3;
}
#endif

void main() {
#ifdef SKINNED
    uvec4 joints = uvec4(in_joints);
    mat4 model = in_weights.x * transforms.model[in_entity + joints.x]
               + in_weights.y * transforms.model[in_entity + joints.y]
               + in_weights.z * transforms.model[in_entity + joints.z]
               + in_weights.w * transforms.model[in_entity + joints.w];
#else
    mat4 model = transforms.model[in_entity];
#endif
#ifdef CUTOUT
#ifdef MATERIAL_UVS
    // Ausgestanzte Modelle mit set-model-material-uvs lesen die Deckkraft der Farbkarte an derselben schon
    // transformierten Koordinate wie der Bilddurchgang (morph.glsl, map_uvs): UV-Lage und KHR_texture_transform
    // des Materials gelten damit auch im Schatten. Ohne die Angabe bleibt es bei UV0 (eigene Pipeline).
    vec4 first_pair, second_pair, third_pair;
    map_uvs(in_uv, first_pair, second_pair, third_pair);
    out_uv = first_pair.xy;
#else
    out_uv = in_uv;
#endif
#endif
    vec3 position = in_position;
#ifdef SHADOW_PROGRAM
    vec3 normal = in_normal;
    apply_morphs(in_entity, position, normal);
    out_uv = in_uv;
    map_uvs(in_uv, out_map_uv[0], out_map_uv[1], out_map_uv[2]);
    vec3 program_normal;
    program_inputs(out_program_layers, out_program_color, program_normal);
    out_program_normal = program_normal;
    // Ort im Modell nach den Verformungen, Weltort und Weltnormale wie im Bild.
    out_program_object = position;
#ifdef SKINNED
    if (shape.skin_world.y > 0.5) {
        mat3 world_inverse = inverse(mat3(transforms.model[int(in_entity) + int(shape.skin_world.x)]));
        out_normal = transpose(world_inverse) * (world_inverse * (mat3(model) * normal));
    } else {
        out_normal = transpose(inverse(mat3(model))) * normal;
    }
#else
    out_normal = transpose(inverse(mat3(model))) * normal;
#endif
    out_vertex_color = vertex_color();
    out_instance = uint(gl_InstanceIndex);
    vec3 world = (model * vec4(position, 1.0)).xyz;
    out_position = world;
    program_model = mat3(model);
#ifdef SKINNED
    if ((int(shape.morph.x) & 128) != 0) {
        program_model = mat3(transforms.model[int(in_entity) + int(shape.skin_world.x)]);
        program_skin = inverse(program_model) * mat3(model);
    }
#endif
    run_vertex_programs(out_program_layers, out_program_color, program_normal, world, position, out_normal);
    gl_Position = light.light_view_projection * vec4(world, 1.0);
#else
    vec3 unused = vec3(0.0);
    apply_morphs(in_entity, position, unused);
    // Die letzte Zeile der Matrix zählt nicht mit (wie in mesh.vert): Dort stehen Kennzeichen der Entity (Rang im
    // Bewuchs, keine Schatten empfangen, Überblenden der Detailstufen). Mit ihr gerechnet verzerrte sich der
    // Schatten jeder Entity, die gerade zwischen zwei Stufen überblendet oder keinen Schatten empfängt.
    gl_Position = light.light_view_projection * vec4((model * vec4(position, 1.0)).xyz, 1.0);
#endif
}
