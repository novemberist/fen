#version 450
#extension GL_GOOGLE_include_directive : require

// Schattendurchgang für Teile mit wirksamer Materialmaske (Mischart masked, Kabel an Oberfläche → Maske).
// Derselbe Interpreter wie im Bild (uv_program.glsl, Stufe 2 über SpecId 0, eine Pipeline für alle Masken) rechnet das
// Programm der Maske (nur Ausgang surface: z Maske, w 4) mit denselben Parametern, Uhren, Programmkarten und Eingaben
// wie das Farbprogramm im Bild. Wie in mesh.frag ersetzt z bei gesetztem Alpha-Bit (4 in w) das Alpha, begrenzt auf
// 0..1; ohne Bit (gescheitertes Programm) gilt das Grundalpha (Farbkarte mal Grundfarbe). Unter der Schwelle verwerfen,
// bei Gleichheit behalten; eine Schwelle über 1 rastert (Mischart dither, dither.glsl). Eckpunkte: shadow.vert
// mit -DSHADOW_PROGRAM.
// build.sh übersetzt dieselbe Quelle mit -DUV_SPECIALIZED zu den Familien shadow_mask_uvspec,
// _uvspecproc und _uvspecshort (wie mesh.frag; Strom aus uv_program_special.glsl, eine Pipeline je Maskenstruktur im
// Pool der spezialisierten Pipelines). Der Interpreter bleibt Rückfall.

layout(location = 0) in vec2 in_uv;
layout(location = 1) in vec4 in_map_uv[3];
layout(location = 4) in vec4 in_program_layers;
layout(location = 5) in vec4 in_program_color;
layout(location = 6) in vec3 in_program_normal;
layout(location = 7) in vec3 in_program_object;
layout(location = 8) in vec3 in_position;
layout(location = 9) in vec3 in_normal;
layout(location = 10) in vec4 in_vertex_color;
// Nummer des Exemplars (gl_InstanceIndex, mit dem ersten Exemplar des Auftrags).
layout(location = 11) flat in uint in_instance;
// Ergebnisse der Eckpunktprogramme (shadow.vert).
layout(location = 12) in vec4 in_program_vertex[4];

// Teilkarten wie in mesh.frag (Farbe, Normale, Oberfläche, Glanzstärke, Glanzfarbe, Emission; ohne Karte die Farbkarte),
// dann Abhängigkeitsplatz, Programmkarten 1 und 2 und der Würfel.
layout(set = 2, binding = 0) uniform sampler2D albedo;
layout(set = 2, binding = 1) uniform sampler2D normal_map;
layout(set = 2, binding = 2) uniform sampler2D surface_map;
layout(set = 2, binding = 3) uniform sampler2D specular_map;
layout(set = 2, binding = 4) uniform sampler2D specular_color_map;
layout(set = 2, binding = 5) uniform sampler2D emissive_map;
layout(set = 2, binding = 6) uniform sampler2D dependent_map;
layout(set = 2, binding = 7) uniform sampler2DArray program_map_1;
layout(set = 2, binding = 8) uniform sampler2DArray program_map_2;
layout(set = 2, binding = 9) uniform samplerCubeArray program_cube;

layout(std430, set = 2, binding = 10) readonly buffer UvPrograms {
    uvec4 word[];
} uv_programs;

// Parameter (vier Vierer) und Zusatzvierer (drei) je Exemplar, sieben Vierer je Zeile; die Zeile des
// ersten Exemplars des Auftrags und dessen Nummer stehen in mask.values.yz. So teilt ein gesetzter Parameter je Entity
// den Auftrag nicht.
layout(std430, set = 2, binding = 11) readonly buffer ShadowParams {
    vec4 row[];
} shadow_params;

layout(set = 3, binding = 0) uniform ShadowMask {
    vec4 base_color; // Grundfarbe des Teils (ohne Eckpunktfarbe)
    vec4 values;     // x: Schwelle (cutoff), y: erste Zeile der Parameter (Bits), z: erstes Exemplar (Bits)
} mask;

// Derselbe Block wie in mesh.frag (Wort 9 trägt hier das Programm der Maske).
layout(set = 3, binding = 1) uniform UvDraw {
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

vec4 uv_program_sample(uint map, vec2 at);
vec4 uv_program_map_texel(uint map);

uint shadow_param_row() {
    return 7u * (floatBitsToUint(mask.values.y) + in_instance - floatBitsToUint(mask.values.z));
}

vec4 uv_program_param(uint k) {
    return shadow_params.row[shadow_param_row() + (k & 3u)];
}

vec4 uv_program_dyn(uint k) {
    return shadow_params.row[shadow_param_row() + 4u + k % 3u];
}

vec4 uv_program_cube(uint slot, vec3 direction) {
    return texture(program_cube, vec4(direction, float(int(slot) - 3)));
}

vec4 uv_program_cube_bias(uint slot, vec3 direction, float bias_value) {
    return texture(program_cube, vec4(direction, float(int(slot) - 3)), bias_value);
}

// Szenentiefe, Attribute und Modellmatrix liest kein Schattenprogramm (Graph und Materialregel weisen sie ab).
vec4 uv_program_scene_depth(vec2 at) {
    return vec4(0.0);
}

float uv_program_scene_distance() {
    return 0.0;
}

vec4 uv_program_attribute(uint k) {
    return vec4(0.0);
}

mat3 uv_program_model() {
    return mat3(0.0);
}

#ifndef UV_SPECIALIZED
#define UV_PROCEDURAL
#endif
#ifdef UV_SPECIALIZED
// Spezialisiert wie in mesh.frag: Stelle der Uhr in der Anweisung; Platz zur Auswahl (7: Programm der Maske in Wort 9).
float uv_program_value(uint at) {
    return uv_draw.clocks[at / 4u][at % 4u];
}

uint uv_program_slot(uint selector) {
    if (selector == 7u) return uv_draw.color.x & 0xffffu;
    if (selector == 8u) return uv_draw.color.y & 0xffffu;
    uint m = selector - 1u;
    uint word = m < 2u ? uv_draw.maps.x : (m < 4u ? uv_draw.maps.y : uv_draw.maps.z);
    return (word >> (16u * (m & 1u))) & 0xffffu;
}
#endif
vec3 uv_program_slope(vec4 a) {
    return max(abs(dFdx(a.xyz)), abs(dFdy(a.xyz)));
}
bool uv_program_coordinate_frame(vec2 c, vec3 n, out vec3 tangent, out vec3 bitangent) {
    vec3 dp1 = dFdx(in_position);
    vec3 dp2 = dFdy(in_position);
    vec2 duv1 = dFdx(c);
    vec2 duv2 = dFdy(c);
    vec3 dp2_perp = cross(dp2, n);
    vec3 dp1_perp = cross(n, dp1);
    vec3 along = dp2_perp * duv1.x + dp1_perp * duv2.x;
    vec3 across = dp2_perp * duv1.y + dp1_perp * duv2.y;
    float orientation = dot(dp1, dp2_perp);
    float scale = max(dot(along, along), dot(across, across));
    tangent = vec3(0.0);
    bitangent = vec3(0.0);
    if (!(scale > 0.0) || orientation == 0.0 || isinf(scale)) return false;
    float inverse = sign(orientation) * inversesqrt(scale);
    tangent = along * inverse;
    bitangent = -across * inverse;
    return true;
}
#include "uv_program.glsl"
#ifdef UV_SPECIALIZED
#include "uv_program_special.glsl"
#endif
#include "program_border.glsl"
#include "dither.glsl"

vec4 uv_program_sample(uint map, vec2 at) {
    uint slot = map & 3u;
    float layer = float(map >> 2u);
    uint flags = (uv_draw.color.z >> (4u * min(slot, 2u))) & 15u;
    if ((flags & 3u) != 0u) {
        float lod = 0.0;
        if (slot == 1u) lod = textureQueryLod(program_map_1, at).x;
        else if (slot == 2u) lod = textureQueryLod(program_map_2, at).x;
        else lod = textureQueryLod(dependent_map, at).x;
        if (slot == 1u) return program_border_sample(program_map_1, at, layer, flags, lod);
        if (slot == 2u) return program_border_sample(program_map_2, at, layer, flags, lod);
        return program_border_sample(dependent_map, at, flags, lod);
    }
    switch (slot) {
    case 1u: return texture(program_map_1, vec3(at, layer));
    case 2u: return texture(program_map_2, vec3(at, layer));
    default: return texture(dependent_map, at);
    }
}

// Wirksame UV je Teilkarte wie in mesh.frag (UV der Materialkarten, nach den UV-Programmen der Karten).
vec2 program_uv0 = vec2(0.0), program_uv1 = vec2(0.0), program_uv2 = vec2(0.0);
vec2 program_uv3 = vec2(0.0), program_uv4 = vec2(0.0), program_uv5 = vec2(0.0);

vec4 uv_program_map_texel(uint map) {
    switch (map) {
    case 0u: return texture(albedo, program_uv0);
    case 1u: return texture(normal_map, program_uv1);
    case 2u: return texture(surface_map, program_uv2);
    case 3u: return texture(specular_map, program_uv3);
    case 4u: return texture(specular_color_map, program_uv4);
    default: return texture(emissive_map, program_uv5);
    }
}

#ifdef UV_SPECIALIZED
void uv_special_emitted(uint which, vec2 uv) {
    if (uv_special_map_0 == which + 1u) program_uv0 = uv;
    if (uv_special_map_1 == which + 1u) program_uv1 = uv;
    if (uv_special_map_2 == which + 1u) program_uv2 = uv;
    if (uv_special_map_3 == which + 1u) program_uv3 = uv;
    if (uv_special_map_4 == which + 1u) program_uv4 = uv;
    if (uv_special_map_5 == which + 1u) program_uv5 = uv;
}
#endif

uint uv_draw_slot(uint m) {
    uint word = m < 2u ? uv_draw.maps.x : (m < 4u ? uv_draw.maps.y : uv_draw.maps.z);
    return (word >> (16u * (m & 1u))) & 0xffffu;
}

void main() {
    program_uv0 = in_map_uv[0].xy; program_uv1 = in_map_uv[0].zw; program_uv2 = in_map_uv[1].xy;
    program_uv3 = in_map_uv[1].zw; program_uv4 = in_map_uv[2].xy; program_uv5 = in_map_uv[2].zw;
    // Grundfarbe wie im Bild: Faktor mal Eckpunktfarbe, außer ein Programm liest vertex-color (Wort 9, Bit 26).
    vec4 base_color = mask.base_color * ((uv_draw.color.x & 0x4000000u) != 0u ? vec4(1.0) : in_vertex_color);
    UvProgramInputs given;
    given.uv[0] = in_uv;
    given.uv[1] = in_program_layers.xy;
    given.uv[2] = in_program_layers.zw;
    given.color = in_program_color;
    given.normal = in_program_normal;
    given.view = vec3(0.0);
    given.object = in_program_object;
    given.world = in_position;
    given.world_normal = in_normal;
    given.vertex[0] = in_program_vertex[0];
    given.vertex[1] = in_program_vertex[1];
    given.vertex[2] = in_program_vertex[2];
    given.vertex[3] = in_program_vertex[3];
    given.vertex_bad = 0u;
    given.basis = mat3(0.0);
    given.basis_bad = (uv_draw.maps.w >> 20u & 3u) != 0u;
    given.base_color = base_color;
    given.clip = vec4(0.0);
    given.projection = vec4(0.0);
    given.scene_depth_bad = true;
    given.vertex_color = in_vertex_color;
    given.screen_uv = vec2(0.0);
    vec4 surface = vec4(0.0);
    bool have_surface = false;
#ifdef UV_SPECIALIZED
    // Alle Programme als gerade Folge; Teilkarten-UV aus den Ausgängen (uv_special_emitted), Maske aus surface.
    vec2 o0, o1, o2, o3;
    uint special_failed;
    uv_special_run(given, o0, o1, o2, o3, special_failed);
    program_uv0 = uv_special_pick(uv_special_map_0, in_map_uv[0].xy, o0, o1, o2, o3);
    surface = uv_special_surface;
    have_surface = (uv_special_color & 32u) != 0u;
#else
    // Wie in mesh.frag: erst die UV-Programme der Karten, dann (siebter Durchgang) das Programm der Maske.
    for (uint m = 0u; m < 7u; m++) {
        uint slot = m < 6u ? uv_draw_slot(m) : uv_draw.color.x & 0xffffu;
        if (slot == 0u) continue;
        vec4 r0, r1, r2, r3, r4, r5, r6, r7;
        uint bad, head;
        uv_program_execute(slot, given, r0, r1, r2, r3, r4, r5, r6, r7, bad, head);
        bool failed;
        if (m == 6u) {
            for (uint k = 0u; k < 4u; k++) {
                uint kind = (head >> (8u * k + 3u)) & 31u;
                if (kind != UV_OUT_SURFACE) continue;
                surface = uv_program_output((head >> (8u * k)) & 7u, kind, r0, r1, r2, r3, r4, r5, r6, r7, bad, failed);
                have_surface = true;
            }
            continue;
        }
        vec2 result = uv_program_result(head, r0, r1, r2, r3, r4, r5, r6, r7, bad, failed);
        switch (m) {
        case 0u: program_uv0 = result; break;
        case 1u: program_uv1 = result; break;
        case 2u: program_uv2 = result; break;
        case 3u: program_uv3 = result; break;
        case 4u: program_uv4 = result; break;
        default: program_uv5 = result; break;
        }
    }
#endif
    float alpha = texture(albedo, program_uv0).a * base_color.a;
    uint parts = have_surface ? uint(clamp(surface.w, 0.0, 7.0)) : 0u;
    if ((parts & 4u) != 0u) alpha = clamp(surface.z, 0.0, 1.0);
    // Eine Schwelle über 1 rastert (Mischart dither) wie im Bild, bezogen auf den Ursprung des Atlasfelds.
    if (mask.values.x > 1.0 ? dither_drops(alpha) : alpha < mask.values.x) discard;
}
