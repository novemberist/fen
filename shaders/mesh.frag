#version 450
#extension GL_GOOGLE_include_directive : require
#extension GL_EXT_samplerless_texture_functions : require

// Beleuchtung nach dem Metall-Rauheit-Modell (wie in glTF): eine Sonne, Umgebungslicht und Punktlichter.
// Gerechnet wird linear; die Lichtfarben enthalten ihre Stärke in Einheiten, bei denen eine weiße, stumpfe
// Fläche unter Licht der Farbe 1 genau weiß erscheint.

layout(location = 0) in vec3 in_normal;
layout(location = 1) in vec2 in_uv;
layout(location = 2) in vec4 in_base_color;
layout(location = 3) in vec3 in_position;
layout(location = 4) in vec2 in_light_uv;
// 1: Auf dieses Exemplar fallen keine Schatten von Sonne und Strahlern (set_shadow_receive).
layout(location = 5) flat in float in_shadeless;
// Überblenden der Detailstufen (siehe mesh.vert): 0 alles, positiv bleibt dieser Anteil, negativ der Rest.
layout(location = 6) flat in float in_fade;
#ifdef TANGENTS
layout(location = 7) in vec4 in_tangent;
#endif
#ifdef MATERIAL_UVS
// Texturkoordinaten der Materialkarten, paarweise Farbe/Normale, Oberfläche/Glanzstärke, Glanzfarbe/Emission.
layout(location = 8) in vec4 in_map_uv[3];
#endif
#ifdef UV_PROGRAMS
// Eingaben der UV-Programme: UV1 und UV2 roh, wirksame Farbe und Normale, je unverändert interpoliert.
layout(location = 11) in vec4 in_program_layers;
layout(location = 12) in vec4 in_program_color;
layout(location = 13) in vec3 in_program_normal;
// Ergebnisse der Eckpunktprogramme (mesh.vert).
layout(location = 14) in vec4 in_program_vertex[4];
// Ort im Raum des Modells (mesh.vert, `object`).
layout(location = 19) in vec3 in_program_object;
// Rohe Eckpunktfarbe COLOR_0 (mesh.vert, `vertex-color`; ohne (1, 1, 1, 1)).
layout(location = 20) in vec4 in_program_vertex_color;
#endif

layout(location = 0) out vec4 out_color;
// Für Spiegelungen im Bildraum (reflect.frag): rg die Normale, gestaucht auf zwei Zahlen, b der Anteil, den die
// Fläche senkrecht betrachtet spiegelt, a ihre Glätte. Durchsichtiges schreibt hier nicht (Pipeline).
#ifdef MSAA_TARGETS
// Mehrfachabtastung: Im Durchgang mit mehreren Abtastungen stehen statt der Oberfläche in Gleitkomma zwei
// Ganzzahlziele, aus denen das Auflösen genau eine Abtastung nimmt (nie ein Gemisch): die vier Halbzahlen der
// Oberfläche als Bits und die Tiefe als Bits von gl_FragCoord.z. msaa_settle.frag bringt beides danach in die
// gewöhnliche Oberfläche und Tiefe. Gerechnet wird wie ohne; main heißt dafür msaa_shade.
layout(location = 1) out uvec4 out_surface_bits;
layout(location = 2) out uint out_depth_bits;
vec4 out_surface;
// Alpha-to-Coverage (lighting.fog_range.w > 0): Deckung des Bildpunkts, die das neue main als Alpha schreibt; 1
// für alles, was nicht ausgestanzt ist (ein deckendes Material mit Alpha unter 1 bliebe sonst löchrig).
float msaa_coverage;
#define main msaa_shade
#else
layout(location = 1) out vec4 out_surface;
#endif

// SDL3 GPU erwartet Sampler des Fragment-Shaders in Set 2 und seine Uniform-Buffer in Set 3.
layout(set = 2, binding = 0) uniform sampler2D albedo;
// Tiefe der Szene aus Sicht der Sonne; der Sampler vergleicht sie mit dem übergebenen Wert.
layout(set = 2, binding = 1) uniform sampler2DShadow shadow_map;
// Normalenkarte im Tangentenraum und Karte mit Rauheit (grün) und Metall (blau); beide als Zahlen, nicht als Farben.
layout(set = 2, binding = 2) uniform sampler2D normal_map;
layout(set = 2, binding = 3) uniform sampler2D surface_map;
// Vorberechnetes indirektes Licht an einem Gitter von Messpunkten: sechs Blöcke nebeneinander entlang x, einer je
// Richtung (+x, -x, +y, -y, +z, -z).
layout(set = 2, binding = 4) uniform sampler3D probes;

// Lichtkarte: das feste Licht der Fläche, vorberechnet, über die zweite Texturkoordinate gelesen. Ohne eigene
// ist hier irgendein Bild gebunden, und material.lightmap.x ist 0.
layout(set = 2, binding = 5) uniform sampler2D light_map;
// Umgebungskarte des Materials: eine Kugelkarte, gelesen an der Richtung, in die der Blick an der Fläche abprallt
// (environment_uv). Ohne Karte ist hier irgendein Bild gebunden, und material.environment.x ist 0.
layout(set = 2, binding = 6) uniform sampler2D environment_map;

layout(set = 2, binding = 7) uniform sampler2D specular_map;
layout(set = 2, binding = 8) uniform sampler2D specular_color_map;
layout(set = 2, binding = 9) uniform sampler2D emissive_map;
#define MAP_SAMPLERS 10

// Abhängigkeitsplatz: genau ein Sampler hinter den Materialkarten und vor den Luftsamplern. Parallax bindet hier die
// Höhenkarte (R16, linear, Weiß hoch); die abhängige Abtastung der UV-Programme und Platz 0 der Materialprogramme
// nehmen denselben Platz mit demselben Samplervorrat. Die Varianten UV_PROGRAMS haben ihn immer (ohne Karte ist
// irgendein Bild gebunden und kein Programm liest es).
#if defined(PARALLAX) || defined(UV_PROGRAMS)
#define DEPENDENT_MAP
#endif
#ifdef DEPENDENT_MAP
layout(set = 2, binding = MAP_SAMPLERS) uniform sampler2D dependent_map;
#ifdef UV_PROGRAMS
// Programmkarten 1 und 2 der Materialprogramme (`sample 1`/`sample 2`): je eigener Farbraum und Sampler; ohne Karte
// ist irgendein Bild gebunden und kein Programm liest es. Dahinter die Würfel (Programmkarten 3 und 4, `cube` und
// `cube-bias`) als ein Cube-Array: Schichten 0..5 sind Platz 3 (+X −X +Y −Y +Z −Z), 6..11 Platz 4. So bleiben beide
// Würfel in einer Bindung (SDL erlaubt 16 Sampler je Stufe); ohne Würfel ein leerer (1 × 1 je Fläche).
// Programmkarten 1 und 2 sind Schichtbilder (bis zu zwei Dateien je eine Schicht im eigenen Farbraum, mehr: Platz 1
// die Farbbilder als sRGB-Schichten, Platz 2 die Zahlenbilder als lineare); `sample` nennt Platz + 4 · Schicht.
layout(set = 2, binding = MAP_SAMPLERS + 1) uniform sampler2DArray program_map_1;
layout(set = 2, binding = MAP_SAMPLERS + 2) uniform sampler2DArray program_map_2;
#ifdef SCENE_DEPTH
// Am Platz des Würfels steht die Tiefenkopie nach dem deckenden Durchgang. Ein Teil mit :scene-depth liest keinen
// Würfel (das Laden weist die Kombination ab), und so bleibt es bei 16 Samplern je Stufe (SDL-Grenze).
layout(set = 2, binding = MAP_SAMPLERS + 3) uniform sampler2D scene_depth_map;
#else
layout(set = 2, binding = MAP_SAMPLERS + 3) uniform samplerCubeArray program_cube;
#endif
#define SCENE_SAMPLERS (MAP_SAMPLERS + 4)
#else
#define SCENE_SAMPLERS (MAP_SAMPLERS + 1)
#endif
#else
#define SCENE_SAMPLERS MAP_SAMPLERS
#endif

#ifdef ATMOSPHERE
#define AIR_BINDING SCENE_SAMPLERS
#define AIR_UNIFORM 2
#endif
// Die drei Schichten der Decals vor dem Licht (0 Farbe, 1 Normale in der Welt, 2 Rauheit und Metall; vormultipliziert,
// Alpha der Rest der Fläche), gelesen am Bildpunkt. Sie folgen auf alle Sampler (SDL: Texturen nur zum Lesen hinter
// den Samplern, vor den Speicher-Buffern) und sind immer gebunden; ohne solche Decals eine leere, die
// material.mirror.y = 0 nicht liest.
// Tiefenfeld: Hinter den Decals liegt immer die eigene Atlastextur des Felds (nur zum Lesen, ohne Sampler: SDL erlaubt
// höchstens 16 Sampler je Stufe, und die größten Fassungen brauchen alle); ohne Sichtbarkeit ist eine
// 1×1×1-Ersatztextur gebunden und lighting.probe_counts.w = 0 liest sie nicht.
// Erst danach kommen die Speicher-Buffer.
#ifdef ATMOSPHERE
#define DECAL_LAYERS_BINDING (SCENE_SAMPLERS + 2)
#else
#define DECAL_LAYERS_BINDING SCENE_SAMPLERS
#endif
#define FIELD_ATLAS_BINDING (DECAL_LAYERS_BINDING + 1)
#define BUFFER_BINDINGS (DECAL_LAYERS_BINDING + 2)
layout(set = 2, binding = DECAL_LAYERS_BINDING) uniform texture2DArray decal_layers;
#define WORLD_BINDING (BUFFER_BINDINGS + 1)
// Umgebung je Bereich: Umgebungslicht, Sonnenfarbe und Dunst dieser Entity; area_environment_begin setzt sie am Anfang
// von main aus dem Uniform-Block oder dem Satz ihres Bereichs.
// area_sky_share: Anteil des Himmelslichts stumpfer Flächen (0, wenn der Bereich das Umgebungslicht nennt).
#define AREA_ENVIRONMENT
vec3 area_ambient;
vec3 area_sun;
vec4 area_fog;
vec4 area_fog_range;
float area_fog_own;
float area_sky_share;
// Im Übergangsband rechnet der Dunst einmal mit den Werten der Szene (area_fog_scene) und einmal mit denen des
// Bereichs und mischt die Ergebnisse mit area_fog_share (1: nur der Bereich, auch ohne Bereich).
bool area_fog_scene;
float area_fog_share;
#define FOG_VALUE (area_fog_scene ? lighting.fog : area_fog)
#define FOG_RANGE (area_fog_scene ? lighting.fog_range : area_fog_range)
#define FOG_OWN (area_fog_scene ? lighting.light_wave.y : area_fog_own)
#define FOG_SUN (area_fog_scene ? lighting.sun_color.rgb : area_sun)
#ifndef ATMOSPHERE
#define fog_clear fog_clear_area
#define with_fog with_fog_area
#endif
#include "lighting.glsl"
#include "reflection_surface.glsl"
#include "dither.glsl"
#ifndef ATMOSPHERE
#undef fog_clear
#undef with_fog
float fog_clear(float distance_to_point) {
    if (area_fog_share >= 1.0) return fog_clear_area(distance_to_point);
    area_fog_scene = true;
    float outside = fog_clear_area(distance_to_point);
    area_fog_scene = false;
    return mix(outside, fog_clear_area(distance_to_point), area_fog_share);
}
vec3 with_fog(vec3 color, vec3 to_point, float distance_to_point) {
    if (area_fog_share >= 1.0) return with_fog_area(color, to_point, distance_to_point);
    area_fog_scene = true;
    vec3 outside = with_fog_area(color, to_point, distance_to_point);
    area_fog_scene = false;
    return mix(outside, with_fog_area(color, to_point, distance_to_point), area_fog_share);
}
#endif

// Lichter und ihr Gitter als Zahlenreihe (Aufbau in src/scene/light_cells.f90). Speicher-Buffer folgen im Satz 2
// auf die Texturen.
layout(std430, set = 2, binding = BUFFER_BINDINGS)
readonly buffer LightData {
    float value[];
} light_data;

#ifdef UV_PROGRAMS
// UV-Programme je Materialkarte: der Vorrat aller Programme als Vierer (uv_program_pool%gpu_words) hinter den übrigen
// Speicher-Buffern, und je Auftrag der Block UvDraw (208 Bytes; derselbe im Eckpunkt) hinter den übrigen Uniforms.
#ifdef ATMOSPHERE
layout(std430, set = 2, binding = BUFFER_BINDINGS + 2)
#else
layout(std430, set = 2, binding = BUFFER_BINDINGS + 1)
#endif
readonly buffer UvPrograms {
    uvec4 word[];
} uv_programs;

#ifdef ATMOSPHERE
layout(set = 3, binding = 3)
#else
layout(set = 3, binding = 2)
#endif
uniform UvDraw {
    // xyz: Platz (1..256, 0 keins) des Fragmentprogramms je Karte zu 16 Bit: Farbe/Normale, Oberfläche/Glanzstärke,
    // Glanzfarbe/Emission. w: Bits 0..15 die Uhren, die die Programme lesen.
    uvec4 maps;
    // Die Werte der Uhren aus maps.w in aufsteigender Folge (höchstens zwölf je Teil).
    vec4 clocks[3];
    // Plätze der Eckpunktprogramme je Ergebnis 0..3 (liest nur mesh.vert; derselbe Block in beiden Stufen).
    uvec4 vertices;
    // X Platz des Farbprogramms (Bits 0..15), Nebel des Ausgangs final (Bits 16..17: 0 keiner, 1 abschwächen,
    // 2 voll), seine Ausgänge (Bits 18..20: albedo, emission, final); y Lichtprogramm;
    // z: je sample-Platz vier Bits (border U/V, nearest, Mips); w frei.
    uvec4 color;
    // Die vier Materialparameter der Regel (param 0..3).
    vec4 params[4];
    // Die drei zusätzlichen Materialvierer dieses Teils je Entity (dyn 0..2), ohne Angabe null.
    vec4 dynamic[3];
    // Projektion mal Blick dieser Kamera und die Größen der Projektion (near, far, aspect, 0) für clip und
    // projection (auf jedem Teil mit Programm) und für scene-distance.
    mat4 view_projection;
    vec4 projection;
    // Breite und Höhe des Bildes in Bildpunkten (screen-uv), z und w frei.
    vec4 screen;
} uv_draw;

uvec4 uv_program_word(uint index) {
    return uv_programs.word[index];
}

float uv_program_clock(uint clock) {
    uint at = uint(bitCount(uv_draw.maps.w & 0xffffu & ((1u << clock) - 1u)));
    return uv_draw.clocks[at / 4u][at % 4u];
}

#ifdef UV_SPECIALIZED
// Spezialisiert: Die Stelle der Uhr in clocks steht schon in der Anweisung.
float uv_program_value(uint at) {
    return uv_draw.clocks[at / 4u][at % 4u];
}

// Platz des Programms zur Auswahl seiner Konstanten (1..6 Karte 0..5, 7 Farbprogramm, 8 Lichtprogramm), immer auf
// 16 Bit maskiert: color.x trägt darüber Nebel, Arten und Schalter, color.y den Glanz. Die Auswahl ist eine
// Spezialisierungskonstante, der Treiber faltet die Wahl.
uint uv_program_slot(uint selector) {
    if (selector == 7u) return uv_draw.color.x & 0xffffu;
    if (selector == 8u) return uv_draw.color.y & 0xffffu;
    uint m = selector - 1u;
    uint word = m < 2u ? uv_draw.maps.x : (m < 4u ? uv_draw.maps.y : uv_draw.maps.z);
    return (word >> (16u * (m & 1u))) & 0xffffu;
}
#endif

// Abhängige Abtastung und Programmkarten; steht hinter uv_program.glsl (Stufe des Interpreters).
vec4 uv_program_sample(uint map, vec2 at);

// Texel der Teilkarte (map k) an ihrer wirksamen UV; steht hinter dem Material-Block.
vec4 uv_program_map_texel(uint map);

// Materialparameter des Auftrags.
vec4 uv_program_param(uint k) {
    return uv_draw.params[k & 3u];
}

// Zusätzlicher Materialvierer k (0..2) des Auftrags (dyn k); Vorgabe null.
vec4 uv_program_dyn(uint k) {
    return uv_draw.dynamic[k % 3u];
}

#ifdef UV_LIGHT_PROGRAMS
// Nur die *_uvlit-Varianten (spezialisiert mit Lichtprogramm): Während das Lichtprogramm rechnet (Stufe Licht, in der
// Schleife über die Lampen, deren Länge je Bildpunkt wechselt), lesen sample und cube ohne Ableitungen die Stufe 0 und
// map k den vor den Lichtern gelesenen Texel.
bool uv_light_stage = false;
vec4 uv_light_map_0 = vec4(0.0), uv_light_map_1 = vec4(0.0), uv_light_map_2 = vec4(0.0);
vec4 uv_light_map_3 = vec4(0.0), uv_light_map_4 = vec4(0.0), uv_light_map_5 = vec4(0.0);
#endif

// Der Würfel mit seinem Sampler und den impliziten Ableitungen der Richtung (Fläche und Lage nach Vulkan).
// slot 3 liest die Schichten 0..5, slot 4 die Schichten 6..11. cube-bias gibt b.x als Mip-Bias zusätzlich zur
// impliziten Ableitung (kein absoluter LOD); die Stufe Licht liest ohne Ableitungen Stufe 0, dort wirkt kein Bias.
vec4 uv_program_cube_sample(uint slot, vec3 direction, bool bias, float bias_value) {
#ifdef SCENE_DEPTH
    // Ein Teil mit Szenentiefe liest keinen Würfel (am Platz des Würfels steht die Tiefenkopie; das Laden weist
    // die Kombination ab): kein gültiges Programm erreicht das hier.
    return vec4(0.0);
#else
    vec4 at = vec4(direction, float(int(slot) - 3));
#ifdef UV_LIGHT_PROGRAMS
    if (uv_light_stage) return textureLod(program_cube, at, 0.0);
#endif
    if (bias) return texture(program_cube, at, bias_value);
    return texture(program_cube, at);
#endif
}

vec4 uv_program_cube(uint slot, vec3 direction) {
    return uv_program_cube_sample(slot, direction, false, 0.0);
}

vec4 uv_program_cube_bias(uint slot, vec3 direction, float bias_value) {
    return uv_program_cube_sample(slot, direction, true, bias_value);
}

// Tiefenwert der Referenz an der Bildschirm-UV at in r.x (roh, ohne Farbraum), sonst null. Ohne die Angabe
// SCENE_DEPTH gibt es keine Tiefenkopie; die Operation scheitert dann (scene_depth_bad in den Eingaben).
vec4 uv_program_scene_depth(vec2 at) {
#ifdef SCENE_DEPTH
    return vec4(texture(scene_depth_map, at).r, 0.0, 0.0, 0.0);
#else
    return vec4(0.0);
#endif
}

// Abstand der Szene hinter diesem Bildpunkt entlang der Blickachse: die Tiefenkopie genau am eigenen Bildpunkt
// und die eigene Tiefe (gl_FragCoord.z), beide linear gemacht (Tiefe 0 nah, 1 fern; perspektivisch n·f / (f − d·(f − n)),
// parallel n + d·(f − n); die Parallelprojektion erkennt die letzte Zeile (0, 0, 0, 1) von view_projection). Ohne
// SCENE_DEPTH nie gerufen (scene_depth_bad).
float uv_program_scene_distance() {
#ifdef SCENE_DEPTH
    float near = uv_draw.projection.x;
    float far = uv_draw.projection.y;
    bool parallel = uv_draw.view_projection[0][3] == 0.0 && uv_draw.view_projection[1][3] == 0.0
                    && uv_draw.view_projection[2][3] == 0.0;
    float scene = texelFetch(scene_depth_map, ivec2(gl_FragCoord.xy), 0).r;
    float own = gl_FragCoord.z;
    precise float span = far - near;
    precise float scene_linear, own_linear, step;
    if (parallel) {
        step = scene * span;
        scene_linear = near + step;
        step = own * span;
        own_linear = near + step;
    } else {
        precise float product = near * far;
        step = scene * span;
        step = far - step;
        scene_linear = product / step;
        step = own * span;
        step = far - step;
        own_linear = product / step;
    }
    precise float distance = scene_linear - own_linear;
    return distance;
#else
    return 0.0;
#endif
}

// Rohe Attribute und Modellmatrix gibt es nur im Eckpunkt (die Materialregel weist attribute in Farbprogrammen ab,
// der Prüfer model außerhalb des Eckpunkts): nie gerufen.
vec4 uv_program_attribute(uint k) {
    return vec4(0.0);
}

mat3 uv_program_model() {
    return mat3(0.0);
}

// Rampen (Stufe 2) rechnen der Interpreter (*_uvprog, SpecId 0 = 2, nur Rückfall) und die spezialisierte Familie
// *_uvspecproc (build.sh setzt dort -DUV_PROCEDURAL); *_uvspec und *_uvlit bleiben ohne den Code.
#if defined(UV_PROGRAMS) && !defined(UV_SPECIALIZED)
#define UV_PROCEDURAL
#endif
#ifdef UV_PROCEDURAL
// Ableitungen der Koordinate von noise für die Blende in der Ferne (uv_procedural_footprint), im einheitlichen
// Ablauf gerufen. Die Nachbarn des Vierer-Blocks bleiben bis zum Ende des Programms für die Ableitungen erhalten.
vec3 uv_program_slope(vec4 a) {
    return max(abs(dFdx(a.xyz)), abs(dFdy(a.xyz)));
}
// Rahmen der Koordinate c auf der Fläche für uv-frame, dieselbe Rechnung wie die Ableitungsbasis in
// tangent_normal (T zu +u, bitangent zu Bild-oben, gemeinsam normiert), um die Normale n. false ohne Richtung.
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
#endif
#include "uv_program.glsl"
#ifdef UV_SPECIALIZED
#include "uv_program_special.glsl"
#endif

#include "program_border.glsl"

// Abhängige Abtastung: die Karte am Abhängigkeitsplatz mit ihrem Sampler (Rand, Filter, Mips je Teil) und den
// impliziten Ableitungen der Programmkoordinate; Farbraum nach dem Format der Karte (Zahlen ohne Kurve oder sRGB).
// Ebenso die Programmkarten 1 und 2 (ohne die Stufe 1 des Interpreters nur Platz 0).
vec4 uv_program_sample(uint map, vec2 at) {
    // map ist Platz + 4 · Schicht (Platz 0 hat nur Schicht 0).
    uint slot = map & 3u;
    float layer = float(map >> 2u);
    uint flags = (uv_draw.color.z >> (4u * min(slot, 2u))) & 15u;
    if ((flags & 3u) != 0u) {
        float lod = 0.0;
#ifdef UV_LIGHT_PROGRAMS
        if (!uv_light_stage) {
#endif
            if (slot == 1u) lod = textureQueryLod(program_map_1, at).x;
            else if (slot == 2u) lod = textureQueryLod(program_map_2, at).x;
            else lod = textureQueryLod(dependent_map, at).x;
#ifdef UV_LIGHT_PROGRAMS
        }
#endif
        if (slot == 1u) return program_border_sample(program_map_1, at, layer, flags, lod);
        if (slot == 2u) return program_border_sample(program_map_2, at, layer, flags, lod);
        return program_border_sample(dependent_map, at, flags, lod);
    }
#ifdef UV_LIGHT_PROGRAMS
    if (uv_light_stage) {
        switch (slot) {
        case 1u: return textureLod(program_map_1, vec3(at, layer), 0.0);
        case 2u: return textureLod(program_map_2, vec3(at, layer), 0.0);
        default: return textureLod(dependent_map, at, 0.0);
        }
    }
#endif
    if (uv_program_level == 0u) return texture(dependent_map, at);
    switch (slot) {
    case 1u: return texture(program_map_1, vec3(at, layer));
    case 2u: return texture(program_map_2, vec3(at, layer));
    default: return texture(dependent_map, at);
    }
}

// Wirksame UV je Teilkarte (Farbe, Normale, Oberfläche, Glanzstärke, Glanzfarbe, Emission) für `map k` des
// Farbprogramms. Im Interpreter nach den UV-Programmen gesetzt, spezialisiert vor dem Strom und von jedem UV-Ausgang
// (uv_special_emitted) nachgeführt.
vec2 program_uv0 = vec2(0.0), program_uv1 = vec2(0.0), program_uv2 = vec2(0.0);
vec2 program_uv3 = vec2(0.0), program_uv4 = vec2(0.0), program_uv5 = vec2(0.0);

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

// Platz des Programms der Karte m (0..5) aus UvDraw.maps; 0 keins.
uint uv_draw_slot(uint m) {
    uint word = m < 2u ? uv_draw.maps.x : (m < 4u ? uv_draw.maps.y : uv_draw.maps.z);
    return (word >> (16u * (m & 1u))) & 0xffffu;
}

vec2 uv_program_map(uint m, vec2 m0, vec2 m1, vec2 m2, vec2 m3, vec2 m4, vec2 m5) {
    switch (m) {
    case 0u: return m0;
    case 1u: return m1;
    case 2u: return m2;
    case 3u: return m3;
    case 4u: return m4;
    default: return m5;
    }
}
#endif

#include "lamps.glsl"

// Lichtebenen der Entity als Maske (Bit k-1: Ebene k). in_shadeless trägt das Kennzeichen „keine
// Schatten“ (Bit 0) und darüber den Lichtebenen-Wert, die Maske mit umgekehrtem Bit der Ebene 1 (0: nur Ebene 1).
// Gerundet: Mit Haut kommt der Wert aus einer Gelenkmatrix (Knoten mal inverse Bindung) und kann um eine Rundung neben
// der ganzen Zahl liegen.
uint entity_light_layers() {
    return ((uint(max(in_shadeless, 0.0) + 0.5) >> 1) & 255u) ^ 1u;
}

// Werte der Entity aus dem Uniform-Block oder, mit Bereich, aus ihrem Satz im Lichtpuffer (Aufbau in
// src/scene/area_environment.f90; Nummer in den Bits 9..18 von in_shadeless, Anfang in lighting.ambient.w + 1).
// Genannte Felder ersetzen die Werte der Szene, im Übergangsband (Gewicht unter 1) gemischt.
void area_environment_begin() {
    area_ambient = lighting.ambient.rgb;
    area_sun = lighting.sun_color.rgb;
    area_fog = lighting.fog;
    area_fog_range = lighting.fog_range;
    area_fog_own = lighting.light_wave.y;
    area_sky_share = 1.0;
    area_fog_scene = false;
    area_fog_share = 1.0;
    if (lighting.ambient.w < 0.5) return;
    uint set = uint(max(in_shadeless, 0.0) + 0.5) >> 9;
    if (set == 0u) return;
    int at = int(lighting.ambient.w + 0.5) - 1 + int(set - 1u) * 16;
    uint fields = uint(light_data.value[at + 3] + 0.5);
    float weight = light_data.value[at + 7];
    bool whole = weight >= 1.0;
    if ((fields & 1u) != 0u) {
        vec3 ambient = vec3(light_data.value[at], light_data.value[at + 1], light_data.value[at + 2]);
        area_ambient = whole ? ambient : mix(area_ambient, ambient, weight);
        area_sky_share = whole ? 0.0 : 1.0 - weight;
    }
    if ((fields & 2u) != 0u) {
        vec3 sun = vec3(light_data.value[at + 4], light_data.value[at + 5], light_data.value[at + 6]);
        area_sun = whole ? sun : mix(area_sun, sun, weight);
    }
    if (lighting.light_wave.z > 0.5) return;
    // Nebel: die Werte des Bereichs ungemischt; im Band mischt with_fog/fog_clear die Wirkung (nicht die Parameter:
    // ein gemischter linearer Nebel aus „keiner“ und 1..8 m wäre am Rand dichter als drinnen).
    if ((fields & 28u) != 0u && !whole) area_fog_share = weight;
    if ((fields & 4u) != 0u) area_fog.w = light_data.value[at + 11];
    if ((fields & 8u) != 0u) area_fog_range.xy = vec2(light_data.value[at + 12], light_data.value[at + 13]);
    if ((fields & 16u) != 0u) {
        area_fog.rgb = vec3(light_data.value[at + 8], light_data.value[at + 9], light_data.value[at + 10]);
        area_fog_own = 1.0;
    }
}

// Ob auf das Exemplar Schatten fallen (Bit 0 von in_shadeless ist „keine Schatten“).
bool receives_shadows() {
    return (uint(max(in_shadeless, 0.0) + 0.5) & 1u) == 0u;
}

layout(set = 3, binding = 1) uniform Material {
    // x Metall, y Rauheit, z Normalenmodus (0 keine, 1 eigene, 2 prozedural mit R=AO/A=Emission), w Ausstanzschwelle
    vec4 surface;
    vec4 emissive;
    vec4 scatter;       // Streuung unter der Oberfläche: rgb die Farbe, die das Licht dabei annimmt, a die Stärke
    vec4 coat;          // Klarlack: x Stärke, y Rauheit; gerichteter Glanz: z Stärke, w Drehung der Richtung
    vec4 sheen;         // Samtglanz: rgb Farbe; w Relief 0..1, plus 2 für Verdeckung aus Oberfläche R
    // x: Faktor der Lichtkarte (0: keine); mit Lichtkarte entfallen Sonne und Umgebungslicht.
    // y: 1 bei der Mischart „addieren“ (die Pipeline zählt das Ergebnis dann zum Bild dazu)
    // zw: Verschiebung der Texturkoordinaten in diesem Bild (wandernde Texturen)
    vec4 lightmap;
    // x: Stärke der Umgebungskarte (0: keine)
    // y: Mischart, 0 kommt als Glanz dazu, 1 „mal 2“ (beleuchtete Farbe mal Bild mal 2, nach Stärke gemischt)
    vec4 environment;
    // Glanzanteil des Nichtmetalls (KHR_materials_specular). rgb: sein Glanz senkrecht betrachtet (ohne Angabe 0,04),
    // a: der Faktor von 0 bis 1, der auch den Glanz bei streifendem Blick begrenzt (ohne Angabe 1)
    vec4 specular;
    // x: frei; y: 1 liest die Schichten der Decals vor dem Licht, sonst 0; z: Bitmaske (Bit 0: R der Oberflächenkarte
    // trägt Verdeckung aus der Datei, Bit 1: interpolierte Tangentenhändigkeit); w: Stärke der Verdeckung.
    vec4 mirror;
    // x Glanzstärke-Karte vorhanden, y Glanzfarbe-Karte vorhanden, z Emissionskarte vorhanden, w frei
    vec4 specular_maps;
#ifdef PARALLAX
    // x Hub in Weltmetern, y Bezugshöhe (midlevel), z/w kleinste/größte Zahl der Suchschritte
    vec4 parallax_height;
    // x/y: Entfernung in Metern, ab der der Effekt abnimmt und bis zu der er ganz weg ist; zw frei
    vec4 parallax_fade;
    // Lage der Höhenkarte: q = UV0 · xy + zw
    vec4 parallax_uv;
#endif
} material;

// Alle Karten an UV0 lesen über dieses Makro. Mit Parallax an der versetzten Koordinate und mit den Ableitungen der
// unversetzten (vor jedem discard gesichert): Der Versatz springt an Kanten der Höhe, die Filterung soll es nicht.
#ifdef PARALLAX
vec2 parallax_shift = vec2(0.0);
vec2 parallax_dx = vec2(0.0);
vec2 parallax_dy = vec2(0.0);
#define MAP_TEXTURE(map, coordinate) textureGrad(map, (coordinate) + parallax_shift, parallax_dx, parallax_dy)
#else
#define MAP_TEXTURE(map, coordinate) texture(map, coordinate)
#endif

#ifdef UV_PROGRAMS
// `map k`: der Texel, den die Engine für Karte k an ihrer wirksamen UV liest; Farbe sRGB dekodiert vor
// in_base_color, Normale roh. Glanzkarten und Emission gibt es nur in ihren Varianten; ohne sie weist der Ladeweg ab.
vec4 uv_program_map_texel(uint map) {
#ifdef UV_LIGHT_PROGRAMS
    if (uv_light_stage) {
        switch (map) {
        case 0u: return uv_light_map_0;
        case 1u: return uv_light_map_1;
        case 2u: return uv_light_map_2;
        case 3u: return uv_light_map_3;
        case 4u: return uv_light_map_4;
        default: return uv_light_map_5;
        }
    }
#endif
    switch (map) {
    case 0u: return MAP_TEXTURE(albedo, program_uv0);
    case 1u: return MAP_TEXTURE(normal_map, program_uv1);
    case 2u: return MAP_TEXTURE(surface_map, program_uv2);
    case 3u: return material.specular_maps.x > 0.5 ? MAP_TEXTURE(specular_map, program_uv3) : vec4(0.0);
    case 4u: return material.specular_maps.y > 0.5 ? MAP_TEXTURE(specular_color_map, program_uv4) : vec4(0.0);
    case 5u: return material.specular_maps.z > 0.5 ? MAP_TEXTURE(emissive_map, program_uv5) : vec4(0.0);
    default: return vec4(0.0);
    }
}
#endif

// Wo die Richtung r (Länge 1, im Raum der Welt) in einer Kugelkarte liegt, deren Achse nach oben zeigt: Die Mitte des
// Bilds ist, was über der Fläche liegt, der Kreis mit dem 0,71-fachen Radius der Horizont, der Rand, was unter ihr
// liegt; oben im Bild ist -z, rechts +x. Die übliche Formel der Kugelkarte, nur mit der Hochachse der Welt an der
// Stelle der Blickachse: So steht die Umgebung in der Welt fest (das Original nennt die Koordinaten „WS“), und die
// eine Richtung, an der die Karte zusammenläuft, zeigt senkrecht nach unten, wo selten etwas spiegelt.
vec2 environment_uv(vec3 r) {
    float m = 2.0 * sqrt(r.x * r.x + r.z * r.z + (r.y + 1.0) * (r.y + 1.0));
    return m > 1e-4 ? r.xz / m + 0.5 : vec2(1.0, 0.5);
}

const float PI = 3.14159265;

// Gerichteter Glanz: die Richtung entlang der Fläche, in der sie feine Rillen oder Fasern hat (gebürstetes Metall,
// Haar, Seide), und wie stark. main setzt beides; ohne gerichteten Glanz bleibt grain_strength 0.
vec3 grain = vec3(0.0);
float grain_strength = 0.0;

// Diffusmodell des direkten Lichts (diffuse.glsl) und die perzeptive Rauheit dafür; main setzt beides aus dem
// Material (material.emissive.w trägt das wirksame Modell: das des Teils oder das der Welt). 0 ist Lambert.
int diffuse_model = 0;
float diffuse_roughness = 1.0;

#include "diffuse.glsl"

// Verteilung der Mikrofacetten (GGX): wie eng das Glanzlicht ist. Mit gerichtetem Glanz ist es entlang der Rillen
// eng wie ohne Richtung und quer zu ihnen breit: Das Glanzlicht zieht sich zu einem Band quer zur Rille.
float distribution(float n_dot_h, float alpha, vec3 n, vec3 h) {
    if (grain_strength > 0.0) {
        float wide = mix(alpha, 1.0, grain_strength * grain_strength);
        vec3 across = cross(n, grain);
        float along_part = dot(grain, h) / alpha;
        float across_part = dot(across, h) / wide;
        float q = along_part * along_part + across_part * across_part + n_dot_h * n_dot_h;
        return 1.0 / (PI * alpha * wide * q * q);
    }
    float a2 = alpha * alpha;
    float d = n_dot_h * n_dot_h * (a2 - 1.0) + 1.0;
    return a2 / (PI * d * d);
}

// Gegenseitige Abschattung der Mikrofacetten (Smith, Näherung nach Schlick).
float geometry(float n_dot_v, float n_dot_l, float alpha) {
    float k = alpha * 0.5;
    return (n_dot_v / (n_dot_v * (1.0 - k) + k)) * (n_dot_l / (n_dot_l * (1.0 - k) + k));
}

// Licht einer Quelle aus Richtung l mit Farbe radiance auf einer Fläche mit Normale n, gesehen aus Richtung v.
// f0 ist der Glanzanteil senkrecht betrachtet, f90 der bei streifendem Blick (1, wo das Material ihn nicht senkt).
vec3 shade(vec3 n, vec3 v, vec3 l, vec3 radiance, vec3 diffuse_color, vec3 f0, float f90, float alpha) {
    float n_dot_l = dot(n, l);
    if (n_dot_l <= 0.0) return vec3(0.0);
    vec3 h = normalize(v + l);
    float n_dot_v = max(dot(n, v), 1e-4);
    float n_dot_h = max(dot(n, h), 0.0);
    vec3 fresnel = f0 + (f90 - f0) * pow(1.0 - max(dot(v, h), 0.0), 5.0);
    float specular = distribution(n_dot_h, alpha, n, h) * geometry(n_dot_v, n_dot_l, alpha) / (4.0 * n_dot_v * n_dot_l);
    // Der Faktor PI gehört zu den Lichteinheiten (siehe oben): Er fehlt beim stumpfen Anteil und steht beim Glanz.
    // Lambert rechnet den Ausdruck direkt; die anderen Modelle ersetzen nur die stumpfe Farbe, die
    // Aufteilung 1 - F zwischen Glanz und Stumpfem bleibt für alle gleich.
    if (diffuse_model == DIFFUSE_LAMBERT)
        return (diffuse_color * (1.0 - fresnel) + PI * specular * fresnel) * radiance * n_dot_l;
    vec3 diffuse = diffuse_reflectance(diffuse_model, diffuse_color, n_dot_l, n_dot_v, dot(l, v), max(dot(l, h), 0.0),
                                       n_dot_h, diffuse_roughness);
    return (diffuse * (1.0 - fresnel) + PI * specular * fresnel) * radiance * n_dot_l;
}

#ifdef UV_LIGHT_PROGRAMS
// Eingaben des Lichtprogramms (die des Farbprogramms, vor den Lichtern gesetzt) und ob es irgendwo scheiterte.
UvProgramInputs uv_light_inputs;
bool uv_light_failed = false;

// Lichtprogramme: ein direktes Licht der Engine (Sonne, Lampe) aus Richtung l mit radiance (Abnahme, Kegel, Wolken und
// Schatten rechnet der Aufrufer wie bei shade). Ohne Lichtprogramm genau shade. Mit Lichtprogramm ersetzt dessen
// Ausgang D den stumpfen Term samt Diffusmodell: diffuse_color · D · radiance, auch wo n · l ≤ 0 ist (die rohe Basis
// kennt n nicht). Mit :specular :engine kommt der Glanz der
// Engine dazu, mit der Aufteilung 1 − F wie in shade (für n · l > 0).
vec3 shade_program(vec3 n, vec3 v, vec3 l, vec3 radiance, vec3 diffuse_color, vec3 f0, float f90, float alpha) {
    if (uv_special_light == 0u) return shade(n, v, l, radiance, diffuse_color, f0, f90, alpha);
    UvProgramInputs inputs = uv_light_inputs;
    inputs.light = l;
    inputs.shading_normal = n;
    bool failed;
    uv_light_stage = true;
    vec3 d = uv_special_light_run(inputs, failed);
    uv_light_stage = false;
    uv_light_failed = uv_light_failed || failed;
    float n_dot_l = dot(n, l);
    if (uv_special_light_specular == 0u || n_dot_l <= 0.0) return diffuse_color * d * radiance;
    vec3 h = normalize(v + l);
    float n_dot_v = max(dot(n, v), 1e-4);
    float n_dot_h = max(dot(n, h), 0.0);
    vec3 fresnel = f0 + (f90 - f0) * pow(1.0 - max(dot(v, h), 0.0), 5.0);
    float specular = distribution(n_dot_h, alpha, n, h) * geometry(n_dot_v, n_dot_l, alpha) / (4.0 * n_dot_v * n_dot_l);
    return (diffuse_color * (1.0 - fresnel) * d + PI * specular * fresnel * n_dot_l) * radiance;
}
#define LIGHT_SHADE shade_program
#else
#define LIGHT_SHADE shade
#endif

// Dreht eine Normale im Tangentenraum (from_map) in die Welt. Die Richtungen entlang der Fläche kommen aus den
// Tangenten des Modells oder ergeben sich aus den Änderungen von Ort und Texturkoordinate zwischen benachbarten Pixeln;
// die Eckpunkte brauchen dafür keine Tangenten. Normalenkarte und Ausgang normal eines Farbprogramms gehen denselben
// Weg.
vec3 tangent_normal(vec3 n, vec3 position, vec2 uv, vec3 from_map) {
#ifdef TANGENTS
    if ((int(material.mirror.z + 0.5) & 2) != 0) {
        // Nur wenn das Modell es verlangt: das interpolierte w unverändert, auch um w = 0, ohne sign()
        // und ohne Rückfall bei kleinem w. Fehlende oder ungültige Tangenten hat der Lader auf null gesetzt (xyz = 0):
        // Sie fallen auf die Ableitungsbasis unten zurück.
        vec3 t = in_tangent.xyz - n * dot(n, in_tangent.xyz);
        if (dot(t, t) > 1e-12) {
            t = normalize(t);
            vec3 b = cross(n, t) * in_tangent.w;
            vec3 mapped = mat3(t, b, n) * from_map;
            if (dot(mapped, mapped) > 1e-12) return normalize(mapped);
            return n;
        }
    } else if (abs(in_tangent.w) > 0.5) {
        vec3 t = in_tangent.xyz - n * dot(n, in_tangent.xyz);
        if (dot(t, t) > 1e-12) {
            t = normalize(t);
            vec3 b = cross(n, t) * sign(in_tangent.w);
            // Mitgelieferte glTF-Basis direkt auswerten; Grün zeigt entlang B nach Bild-oben.
            return normalize(mat3(t, b, n) * from_map);
        }
    }
#endif
    vec3 dp1 = dFdx(position);
    vec3 dp2 = dFdy(position);
    vec2 duv1 = dFdx(uv);
    vec2 duv2 = dFdy(uv);
    vec3 dp2_perp = cross(dp2, n);
    vec3 dp1_perp = cross(n, dp1);
    vec3 tangent = dp2_perp * duv1.x + dp1_perp * duv2.x;
    vec3 bitangent = dp2_perp * duv1.y + dp1_perp * duv2.y;
    // Die Kreuzprodukte enthalten das Vorzeichen der Bildraumorientierung (bei Vulkan meist negativ).
    // Erst damit zeigt tangent zu +u. glTF-Normalen haben +Y nach Bild-oben, also entgegen +v.
    float orientation = dot(dp1, dp2_perp);
    float scale = max(dot(tangent, tangent), dot(bitangent, bitangent));
    // Ohne brauchbare Texturkoordinaten gibt es keine Richtung entlang der Fläche.
    if (scale <= 0.0 || orientation == 0.0) return n;
    float inverse = sign(orientation) * inversesqrt(scale);
    return normalize(mat3(tangent * inverse, -bitangent * inverse, n) * from_map);
}

// Die Normale aus der Karte; ihre Stärke (material.environment.w) streckt xy.
vec3 mapped_normal(vec3 n, vec3 position, vec2 uv) {
    vec3 from_map = MAP_TEXTURE(normal_map, uv).xyz * 2.0 - 1.0;
#ifdef TANGENTS
    from_map.xy *= material.environment.w;
#endif
    return tangent_normal(n, position, uv, from_map);
}

// Richtungslose Lichtkarten behalten ihr Grundlicht. Ein breiter Himmelsanteil verhindert schwarze
// Rückseiten und einen instabilen Nenner; eine vorhandene Sonne steuert höchstens zur Hälfte die Richtung.
// Kein neues direktes Licht und keine zweite Schattenrechnung: nur das Verhältnis der beiden Normalen.
float lightmap_relief(vec3 n, vec3 flat_normal) {
    float sky_mapped = 0.5 + 0.5 * max(n.y, 0.0);
    float sky_flat = 0.5 + 0.5 * max(flat_normal.y, 0.0);
    float sun_level = max(dot(lighting.sun_color.rgb, vec3(0.2126, 0.7152, 0.0722)), 0.0);
    float sun_share = 0.5 * sun_level / (1.0 + sun_level);
    float mapped = mix(sky_mapped, 0.25 + max(dot(n, lighting.sun_direction.xyz), 0.0), sun_share);
    float reference = mix(sky_flat, 0.25 + max(dot(flat_normal, lighting.sun_direction.xyz), 0.0), sun_share);
    return clamp(mapped / reference, 0.5, 1.5);
}

// Vorberechnetes Licht, das eine Fläche mit Normale n am Ort position aus ihrer Halbkugel erreicht: Himmel, soweit
// er von dort zu sehen ist, und was andere Flächen zurückwerfen. inside sagt, wie weit der Ort im Gitter liegt
// (1 ganz, 0 außerhalb; am Rand geht es über einen Abstand weich über).
vec3 probe_light(vec3 position, vec3 n, out float inside) {
    vec3 counts = lighting.probe_counts.xyz;
    vec3 cell = (position + n * lighting.probe_spacing.w - lighting.probe_origin.xyz) / lighting.probe_spacing.xyz;
    vec3 beyond = max(max(-cell, cell - (counts - 1.0)), 0.0);
    inside = 1.0 - clamp(max(beyond.x, max(beyond.y, beyond.z)), 0.0, 1.0);
    // Mitte der Texel; in x bleibt die Probe in ihrem Block.
    vec3 at = (clamp(cell, vec3(0.0), counts - 1.0) + 0.5) / counts;
    // Je Achse die Richtung, in die die Normale zeigt, gewichtet mit dem Quadrat ihres Anteils.
    vec3 weight = n * n;
    vec3 block = vec3(0.0, 2.0, 4.0) + vec3(lessThan(n, vec3(0.0)));
    vec3 light=weight.x * texture(probes, vec3((at.x + block.x) / 6.0, at.y, at.z)).rgb
         + weight.y * texture(probes, vec3((at.x + block.y) / 6.0, at.y, at.z)).rgb
         + weight.z * texture(probes, vec3((at.x + block.z) / 6.0, at.y, at.z)).rgb;
    return light;
}

#include "probe_field.glsl"

// Schatten aus einer Stufe der Karte: 1 im Licht, 0 im Schatten. edge sagt, wie nah der Punkt am Rand des Bereichs
// der Stufe liegt (1 ist der Rand); über 1,5 heißt: außerhalb, die Stufe weiß nichts über ihn.
float cascade_light(int k, vec3 position, vec3 normal, out float edge) {
    // Den Punkt ein Stück entlang der Normale anheben, um zwei Texel der Stufe: Das verhindert Streifen auf schräg
    // beleuchteten Flächen.
    vec4 clip = lighting.shadow_matrix[k] * vec4(position + normal * (2.0 * lighting.shadow_cascade[k].z), 1.0);
    vec3 projected = clip.xyz / clip.w;
    edge = max(abs(projected.x), abs(projected.y));
    // Der Rand bleibt frei, damit die Nachbarproben nicht ins Feld der nächsten Stufe greifen.
    if (edge > 0.99 || projected.z > 1.0 || projected.z < 0.0) {
        edge = 2.0;
        return 1.0;
    }
    // Texturkoordinaten haben den Ursprung links oben, die Projektion hat y nach oben; jede Stufe belegt ihr Feld.
    vec2 uv = vec2(projected.x * 0.5 + 0.5, 0.5 - projected.y * 0.5) * lighting.shadow_atlas.xy + lighting.shadow_cascade[k].xy;
    vec2 texel = lighting.shadow_atlas.zw;
    float depth = projected.z - lighting.shadow_cascade[k].w;
    // Unter Wolken ist das Licht gestreut und der Rand eines Schattens breiter: Die Proben rücken auseinander.
    float spread = 1.0 + 3.0 * lighting.shadow_settings.w;
    float lit = 0.0;
    for (int x = -1; x <= 1; x++) {
        for (int y = -1; y <= 1; y++) {
            lit += texture(shadow_map, vec3(uv + vec2(x, y) * texel * spread, depth));
        }
    }
    return lit / 9.0;
}

// Anteil des Sonnenlichts, der den Punkt erreicht: 1 im Licht, 0 im Schatten, dazwischen am weichen Rand. Es gilt
// die feinste Stufe, in deren Bereich der Punkt liegt; zu ihrem Rand hin geht sie in die nächste über.
// Schatten eines Punktlichts aus seinen sechs Würfelflächen unter der Zeile der Strahler: 1 im Licht, 0 im
// Schatten. code ist der Wert im Lichtsatz über SPOT_SHADOWS (point_code in src/scene/point_shadow.f90: Platz, Feldgröße,
// Stufe der Rampe), record der Eintrag des Lichts. Fläche, Lage im Feld und Tiefe wie dort; der Versatz wächst linear
// mit dem Abstand (Normale um 1,5 Texel, Vergleich 0,01 + 1,5 Texel näher am Licht), nicht mit der nicht linearen Tiefe.
// Strahler (Wert im Lichtsatz über 512): Dasselbe gilt für ihr Feld, verglichen wird die Tiefe von
// Achsabstand minus 0,01 plus 1,5 Texel, und die Normale hebt um 1,5 Texel (zur Lampe hin). So fehlen die Schatten
// dünner Dinge nahe am Boden unter hohen Strahlern nicht. Nah-Ebene 0,1, ferne Ebene und Öffnung wie spot_views in
// engine_scene.f90.
float spot_shadow_linear(int slot, int record, vec3 position, vec3 normal) {
    vec3 center = vec3(light_data.value[record], light_data.value[record + 1], light_data.value[record + 2]);
    float axial = (lighting.spot_matrix[slot] * vec4(position, 1.0)).w;
    if (axial <= 0.0) return 1.0;
    float angle = min(2.0 * acos(clamp(light_data.value[record + 11], -1.0, 1.0)) + 0.1, 3.0);
    // Ein Strahlerfeld hat 1024 Texel (SPOT_MAP_SIZE).
    float texel_world = 2.0 * axial * tan(0.5 * angle) / 1024.0;
    vec3 lift = dot(normal, position - center) <= 0.0 ? normal : -normal;
    vec4 clip = lighting.spot_matrix[slot] * vec4(position + lift * (1.5 * texel_world), 1.0);
    if (clip.w <= 0.0) return 1.0;
    vec3 projected = clip.xyz / clip.w;
    if (max(abs(projected.x), abs(projected.y)) > 0.98 || projected.z > 1.0 || projected.z < 0.0) return 1.0;
    float near_plane = 0.1;
    float far_plane = max(light_data.value[record + 3], 0.5);
    float compared = max(clip.w - (0.01 + 1.5 * texel_world), near_plane);
    float depth = far_plane * (compared - near_plane) / ((far_plane - near_plane) * compared);
    vec2 field = 0.5 * lighting.shadow_atlas.xy;
    vec2 uv = vec2(projected.x * 0.5 + 0.5, 0.5 - projected.y * 0.5) * field
              + vec2(float(slot) * field.x, 2.0 * lighting.shadow_atlas.y);
    float lit = 0.0;
    for (int x = -1; x <= 1; x++) {
        for (int y = -1; y <= 1; y++) {
            lit += texture(shadow_map, vec3(uv + vec2(x, y) * lighting.shadow_atlas.zw, depth));
        }
    }
    return lit / 9.0;
}

float point_shadow(int code, int record, vec3 position, vec3 normal) {
    int c = code - SPOT_SHADOWS - 1;
    int slot = c % 8;
    float size = (c / 8) % 2 == 1 ? 1024.0 : 512.0;
    float level = float(c / 16) / 15.0;
    vec3 d = position - vec3(light_data.value[record], light_data.value[record + 1], light_data.value[record + 2]);
    float dist = max(max(abs(d.x), abs(d.y)), abs(d.z));
    if (dist <= 0.0) return 1.0;
    float texel_world = 2.0 * dist / size;
    // Zur Lampe hin anheben, auch auf abgewandten Flächen eines Lichts ohne Einfallswinkel.
    d += (dot(normal, d) <= 0.0 ? normal : -normal) * (1.5 * texel_world);
    vec3 a = abs(d);
    int face;
    float major;
    vec2 st;
    if (a.x >= a.y && a.x >= a.z) {
        if (d.x >= 0.0) { face = 0; major = d.x; st = vec2(d.z, d.y); } else { face = 1; major = -d.x; st = vec2(-d.z, d.y); }
    } else if (a.y >= a.z) {
        if (d.y >= 0.0) { face = 2; major = d.y; st = vec2(d.x, d.z); } else { face = 3; major = -d.y; st = vec2(d.x, -d.z); }
    } else {
        if (d.z >= 0.0) { face = 4; major = d.z; st = vec2(-d.x, d.y); } else { face = 5; major = -d.z; st = vec2(d.x, d.y); }
    }
    float near_plane = 0.05;
    float far_plane = max(light_data.value[record + 3], 0.5);
    float compared = max(major - (0.01 + 1.5 * texel_world), near_plane);
    float depth = far_plane * (compared - near_plane) / ((far_plane - near_plane) * compared);
    if (depth >= 1.0) return 1.0;
    vec2 ndc = ((size - 6.0) / size) * st / major;
    int per_row = int(4096.0 / size);
    int k = 6 * slot + face;
    vec2 texel = lighting.shadow_atlas.zw;
    vec2 origin = vec2(float(k % per_row) * size * texel.x, 2.5 * lighting.shadow_atlas.y + float(k / per_row) * size * texel.y);
    vec2 uv = origin + vec2(0.5 + 0.5 * ndc.x, 0.5 - 0.5 * ndc.y) * size * texel;
    float lit = 0.0;
    for (int x = -1; x <= 1; x++) {
        for (int y = -1; y <= 1; y++) {
            lit += texture(shadow_map, vec3(uv + vec2(x, y) * texel, depth));
        }
    }
    return mix(1.0, lit / 9.0, level);
}

float sunlight(vec3 position, vec3 normal) {
    if (lighting.shadow_settings.x < 0.5) return 1.0;
    for (int k = 0; k < SHADOW_CASCADES; k++) {
        float edge;
        float lit = cascade_light(k, position, normal, edge);
        if (edge > 1.5) continue;
        float fade = smoothstep(0.85, 0.98, edge);
        if (fade > 0.0) {
            // Hinter der letzten Stufe gibt es keine Schatten mehr.
            float beyond = 1.0;
            if (k + 1 < SHADOW_CASCADES) beyond = cascade_light(k + 1, position, normal, edge);
            lit = mix(lit, beyond, fade);
        }
        return mix(1.0, lit, lighting.shadow_settings.y);
    }
    return 1.0;
}

// Was über das Grundmodell hinausgeht, für ein Licht aus Richtung l mit der Stärke radiance (ohne Schatten):
// Streuung unter der Oberfläche, Klarlack und Samtglanz. through ist der Anteil, der von der Rückseite her
// durchscheint; er wird getrennt geliefert, weil für ihn ein anderer Schatten gilt.
vec3 beyond(vec3 n, vec3 v, vec3 l, vec3 radiance, vec3 diffuse_color, out vec3 through) {
    vec3 extra = vec3(0.0);
    through = vec3(0.0);
    float facing = dot(n, l);
    float amount = material.scatter.a;
    if (amount > 0.0) {
        // Das Licht dringt ein und kommt daneben wieder heraus: Die Grenze zum Schatten wird weich und nimmt
        // die Farbe der Streuung an (bei Haut rötlich).
        float wrap = 0.6 * amount;
        float soft = clamp((facing + wrap) / (1.0 + wrap), 0.0, 1.0);
        extra += diffuse_color * material.scatter.rgb * (soft - max(facing, 0.0)) * radiance;
        // Und es scheint durch: von hinten beleuchtet leuchtet Dünnes auf, am stärksten gegen das Licht gesehen.
        float against = pow(clamp(dot(v, -normalize(l + 0.35 * n)), 0.0, 1.0), 3.0);
        through = diffuse_color * material.scatter.rgb * amount * radiance
                  * (0.6 * against + 0.55 * max(-facing, 0.0));
    }
    if (material.coat.x > 0.0) {
        // Eine zweite, glatte Schicht mit eigenem Glanzlicht; sie spiegelt farblos wie Glas.
        // Der Lack selbst ist glatt, auch über gebürstetem Untergrund.
        float coat_alpha = material.coat.y * material.coat.y;
        // Ohne stumpfen Anteil braucht der Lack kein Diffusmodell.
        float below = grain_strength;
        int model_below = diffuse_model;
        grain_strength = 0.0;
        diffuse_model = DIFFUSE_LAMBERT;
        extra += material.coat.x * shade(n, v, l, radiance, vec3(0.0), vec3(0.04), 1.0, coat_alpha);
        grain_strength = below;
        diffuse_model = model_below;
    }
    // Samt: feine Fasern stehen ab und fangen das Licht am Rand der Form.
    float rim = pow(1.0 - max(dot(n, v), 0.0), 4.0);
    extra += material.sheen.rgb * rim * clamp(facing * 0.5 + 0.5, 0.0, 1.0) * radiance;
    return extra;
}

#ifdef PARALLAX
// Parallax Occlusion Mapping. Die Fläche des Netzes liegt auf der Bezugshöhe; die Höhe z = Hub · (h − Bezug)
// steht entlang ihrer Normale. Gesucht ist der erste Schnitt des Blickstrahls durch den Bildpunkt mit diesem
// Höhenfeld; Ergebnis ist der Versatz der UV0 dorthin. Ort, Tiefe, Licht und Schatten bleiben die des Netzes.
float parallax_height_at(vec2 q, vec2 qx, vec2 qy) {
    return textureGrad(dependent_map, q, qx, qy).r;
}

vec2 parallax_offset(vec3 position, vec3 normal, vec2 uv, vec3 px, vec3 py, vec2 ux, vec2 uy) {
    vec3 n = normalize(normal);
    vec3 toward = lighting.camera_position.xyz - position;
    float away = length(toward);
    if (!(away > 0.0)) return vec2(0.0);
    vec3 v = toward / away;
    float c = dot(n, v);
    // Streifend (unter 0,08) gibt es kein Relief: Der Strahl liefe beliebig weit durch die Karte.
    if (!(c > 0.08)) return vec2(0.0);
    // Welt nach UV aus den Ableitungen des unversetzten Orts und der UV0: a = dP/du, b = dP/dv, gegen die Fläche
    // projiziert. Unabhängig von der Normalenbasis; Spiegelung, Scherung und ungleiche Achsen bleiben erhalten.
    float det = ux.x * uy.y - ux.y * uy.x;
    if (!(abs(det) > 1e-6 * (abs(ux.x * uy.y) + abs(ux.y * uy.x)))) return vec2(0.0);
    vec3 a = (px * uy.y - py * ux.y) / det;
    vec3 b = (py * ux.x - px * uy.x) / det;
    a -= n * dot(n, a);
    b -= n * dot(n, b);
    float aa = dot(a, a), ab = dot(a, b), bb = dot(b, b);
    float gram = aa * bb - ab * ab;
    if (!(gram > 1e-6 * aa * bb)) return vec2(0.0);
    // UV-Versatz je Meter Höhe über der Fläche entlang des Blickstrahls: Gram-Inverse mal Projektion des
    // tangentialen Blickanteils, geteilt durch c.
    vec3 along = v - n * c;
    vec2 g = vec2(dot(a, along), dot(b, along)) / c;
    vec2 per_height = vec2(bb * g.x - ab * g.y, aa * g.y - ab * g.x) / gram;
    // Abblenden, stetig über den Hub vor der Suche: Winkel, Entfernung, Mipstufe der Höhe, UV-Versatz.
    float depth = material.parallax_height.x;
    float weight = smoothstep(0.08, 0.20, c);
    weight *= 1.0 - smoothstep(material.parallax_fade.x, material.parallax_fade.y, away);
    vec2 qx = ux * material.parallax_uv.xy;
    vec2 qy = uy * material.parallax_uv.xy;
    vec2 size = vec2(textureSize(dependent_map, 0));
    float footprint = max(dot(qx * size, qx * size), dot(qy * size, qy * size));
    weight *= 1.0 - smoothstep(2.0, 4.0, 0.5 * log2(max(footprint, 1e-20)));
    float reach = max(abs(per_height.x), abs(per_height.y)) * depth;
    weight *= 1.0 - smoothstep(0.075, 0.10, reach);
    depth *= weight;
    if (!(depth > 1e-5)) return vec2(0.0);
    // Strahl in t von 0 (oberste Höhe) bis depth (unterste): z = top − t, Schnitt bei f(t) = t − depth·(1 − h) = 0.
    float top = depth * (1.0 - material.parallax_height.y);
    vec2 q0 = uv * material.parallax_uv.xy + material.parallax_uv.zw;
    vec2 q_per = per_height * material.parallax_uv.xy;
    int count = int(clamp(ceil(mix(material.parallax_height.z, material.parallax_height.w, 1.0 - clamp(c, 0.0, 1.0))),
                          1.0, 32.0));
    float t_low = 0.0;
    float f_low = -depth * (1.0 - parallax_height_at(q0 + q_per * top, qx, qy));
    if (f_low >= 0.0) return per_height * top;
    float t_high = depth, f_high = 0.0;
    for (int i = 1; i <= count; i++) {
        float t = i == count ? depth : depth * float(i) / float(count);
        float f = t - depth * (1.0 - parallax_height_at(q0 + q_per * (top - t), qx, qy));
        if (f >= 0.0) {
            t_high = t;
            f_high = f;
            break;
        }
        t_low = t;
        f_low = f;
    }
    // Höchstens zwei Proben an Sekantenschnitten, die Klammer bleibt erhalten; der letzte Schnitt ohne Probe.
    for (int k = 0; k < 3; k++) {
        float span = f_high - f_low;
        float t = span > 1e-9 * depth ? t_low - f_low * (t_high - t_low) / span : 0.5 * (t_low + t_high);
        t = clamp(t, t_low, t_high);
        if (k == 2) return per_height * (top - t);
        float f = t - depth * (1.0 - parallax_height_at(q0 + q_per * (top - t), qx, qy));
        if (f >= 0.0) {
            t_high = t;
            f_high = f;
        } else {
            t_low = t;
            f_low = f;
        }
    }
    return vec2(0.0);
}
#endif

// Punktlichter und Strahler der Zelle für die feste Pipeline, in der Reihenfolge der Liste in total
// aufaddiert. check prüft je Licht die Lichtebenen (lamp_reaches). main ruft mit einer Konstanten; der Treiber setzt die
// Funktion ein und baut so zwei Schleifen (Mesa/Intel: im Maschinencode nachgesehen). Eine Prüfung im Rumpf kostete auch
// ohne Ebenen je Licht Befehle.
void fixed_lamps(inout vec3 total, int count, int cell_base, int cell_records, uint layers, bool check, bool shaded,
                 vec3 n) {
    for (int i = 0; i < count; i++) {
        vec3 toward;
        int record = lamp_record(cell_base, cell_records, i);
        if (check && !lamp_reaches(record, layers)) continue;
        vec3 light = lamp_light_fixed(record, in_position, n, toward);
        int slot = int(light_data.value[record + 13]);
        if (slot > 0 && lighting.shadow_settings.x > 0.5 && shaded)
            light *= slot > 512 ? spot_shadow_linear(slot - 513, record, in_position, n)
                : point_shadow(slot, record, in_position, n);
        total += light;
    }
}

// Dasselbe für das Metall-Rauheit-Modell, in color aufaddiert; ein Licht, das schon in der Lichtkarte steckt,
// lässt eine Fläche mit Lichtkarte aus (lightmapped). check wie bei fixed_lamps.
void surface_lamps(inout vec3 color, int count, int cell_base, int cell_records, uint layers, bool check,
                   bool lightmapped, bool extended, vec3 n, vec3 v, vec3 diffuse_color, vec3 f0, float f90,
                   float alpha) {
    for (int i = 0; i < count; i++) {
        int record = lamp_record(cell_base, cell_records, i);
        if (lightmapped && lamp_baked(record)) continue;
        // Lichtebenen von Licht und Entity überschneiden sich nicht: Das Licht wirkt hier nicht.
        if (check && !lamp_reaches(record, layers)) continue;
        vec3 toward;
        vec3 glow = lamp_light(record, in_position, 1.0, toward);
        // Strahler mit Schatten nennen ihr Feld der Schattenkarte (ab 1).
        int slot = int(light_data.value[record + 13]);
        if (slot > 0 && dot(glow, vec3(1.0)) > 0.0 && lighting.shadow_settings.x > 0.5) {
            if (receives_shadows())
                glow *= slot > 512 ? spot_shadow_linear(slot - 513, record, in_position, n)
                    : point_shadow(slot, record, in_position, n);
        }
        if (dot(glow, vec3(1.0)) <= 0.0) continue;
        // Ohne Einfallswinkel gilt die Fläche als zum Licht gewandt: Für den diffusen Anteil, den Glanz und das
        // Durchscheinen rechnet sie mit der Richtung zum Licht als Normale (n·l = 1).
        vec3 shade_normal = lamp_no_incidence(record) ? toward : n;
        color += LIGHT_SHADE(shade_normal, v, toward, glow, diffuse_color, f0, f90, alpha);
        if (extended) {
            vec3 through;
            color += beyond(shade_normal, v, toward, glow, diffuse_color, through) + through;
        }
    }
}

void main() {
    area_environment_begin();
#ifdef UV_PROGRAMS
    bool program_dropped = false;
#endif
#ifdef PARALLAX
    // Ableitungen vor jedem discard und jeder ungleichförmigen Schleife: Ort und UV0 der Fläche des Netzes.
    vec2 parallax_base = in_uv + material.lightmap.zw;
    parallax_dx = dFdx(parallax_base);
    parallax_dy = dFdy(parallax_base);
    vec3 parallax_px = dFdx(in_position);
    vec3 parallax_py = dFdy(in_position);
#endif
    if (in_fade != 0.0) {
        // Ein geordnetes Raster über vier mal vier Bildpunkte: Die feinere Stufe zeichnet die Bildpunkte unter
        // ihrem Anteil, die gröbere genau die übrigen. Zusammen decken sie die Fläche, ohne zu mischen.
        const float RASTER[16] = float[16](0.5, 8.5, 2.5, 10.5, 12.5, 4.5, 14.5, 6.5,
                                           3.5, 11.5, 1.5, 9.5, 15.5, 7.5, 13.5, 5.5);
        ivec2 pixel = ivec2(gl_FragCoord.xy) & 3;
        float level = RASTER[pixel.y * 4 + pixel.x] / 16.0;
#ifdef UV_PROGRAMS
        // Nachbarn für Rauschen und implizite Ableitungen abhängiger Abtastungen bis zum Programmende erhalten.
        program_dropped = in_fade > 0.0 ? level >= in_fade : level < -in_fade;
#else
        if (in_fade > 0.0 ? level >= in_fade : level < -in_fade) discard;
#endif
    }
    // Wandernde Texturen: Das Material verschiebt die Texturkoordinaten mit der Zeit (uv_scroll).
    vec2 uv = in_uv + material.lightmap.zw;
    // Hautflecken haben eigene UV, die außerhalb des Bildrechtecks niemals wiederholen.
#ifdef UV_PROCEDURAL
    if (material.surface.w < 0.0 && (any(lessThan(uv, vec2(0.0))) || any(greaterThan(uv, vec2(1.0))))) {
        if (uv_program_level >= 2u) program_dropped = true;
        else discard;
    }
#else
    if (material.surface.w < 0.0 && (any(lessThan(uv, vec2(0.0))) || any(greaterThan(uv, vec2(1.0))))) discard;
#endif
    // Je Materialkarte eigene, schon transformierte Koordinaten (set-model-material-uvs); sonst lesen alle an uv.
    // Die Verschiebung wandernder Texturen kommt bei jeder Karte dazu.
#if defined(UV_PROGRAMS) && !defined(UV_SPECIALIZED)
    // Interpreter: Die Koordinaten der Karten sind die Globalen, die `map k` liest (keine Kopie, die Register
    // kostete).
    program_uv0 = in_map_uv[0].xy + material.lightmap.zw;
    program_uv1 = in_map_uv[0].zw + material.lightmap.zw;
    program_uv2 = in_map_uv[1].xy + material.lightmap.zw;
    program_uv3 = in_map_uv[1].zw + material.lightmap.zw;
    program_uv4 = in_map_uv[2].xy + material.lightmap.zw;
    program_uv5 = in_map_uv[2].zw + material.lightmap.zw;
#define base_uv program_uv0
#define normal_uv program_uv1
#define surface_uv program_uv2
#define strength_uv program_uv3
#define tint_uv program_uv4
#define glow_uv program_uv5
#elif defined(MATERIAL_UVS)
    vec2 base_uv = in_map_uv[0].xy + material.lightmap.zw;
    vec2 normal_uv = in_map_uv[0].zw + material.lightmap.zw;
    vec2 surface_uv = in_map_uv[1].xy + material.lightmap.zw;
    vec2 strength_uv = in_map_uv[1].zw + material.lightmap.zw;
    vec2 tint_uv = in_map_uv[2].xy + material.lightmap.zw;
    vec2 glow_uv = in_map_uv[2].zw + material.lightmap.zw;
#else
#define base_uv uv
#define normal_uv uv
#define surface_uv uv
#define strength_uv uv
#define tint_uv uv
#define glow_uv uv
#endif
#ifdef PARALLAX
    parallax_shift = parallax_offset(in_position, in_normal, uv, parallax_px, parallax_py, parallax_dx, parallax_dy);
#endif
#ifdef UV_PROGRAMS
    // Ausgänge des Farbprogramms (program_kinds: Bit 0 albedo, 1 emission, 2 final, 5 surface, 6 normal,
    // 7 normal-world; 0 ohne Farbprogramm). normal und normal-world schließen
    // sich aus und teilen program_normal.
    vec4 program_albedo = vec4(0.0), program_emission = vec4(0.0), program_final = vec4(0.0);
    vec4 program_surface = vec4(0.0), program_normal = vec4(0.0);
    uint program_kinds = 0u;
    {
        // UV-Programme: Eine Karte mit Programm liest an dessen Ergebnis statt an ihrer eigenen Koordinate;
        // Karten mit demselben Programm rechnen es einmal. Eingaben roh, ohne uv_scroll (auf solchen Teilen
        // abgewiesen). Das Programm ist je Auftrag gleich: Schleife und Verzweigungen sind einheitlich.
        UvProgramInputs given;
        given.uv[0] = in_uv;
        given.uv[1] = in_program_layers.xy;
        given.uv[2] = in_program_layers.zw;
        given.color = in_program_color;
        given.normal = in_program_normal;
        given.view = in_position - lighting.camera_position.xyz;
        // Ort im Modell, Weltort und Weltnormale (interpoliert, nicht normiert).
        given.object = in_program_object;
        given.world = in_position;
        given.world_normal = in_normal;
        // Eckpunktergebnisse: interpoliert; ein an einem Eckpunkt gescheitertes ist dort eine feste Null.
        given.vertex[0] = in_program_vertex[0];
        given.vertex[1] = in_program_vertex[1];
        given.vertex[2] = in_program_vertex[2];
        given.vertex[3] = in_program_vertex[3];
        given.vertex_bad = 0u;
        // Basis für `basis`: je Teil gewählt (Bits 20..21 von maps.w: 1 native, 2 engine), aus der interpolierten
        // Normale und Tangente; ohne Tangenten ungültig (der Ladeweg weist solche Teile ab).
        uint frame = (uv_draw.maps.w >> 20u) & 3u;
        given.basis = mat3(0.0);
        given.basis_bad = false;
        // Grundfarbe für das Farbprogramm (die Parameter liest uv_program_param aus UvDraw).
        given.base_color = in_base_color;
        // Bildschirmlage des Bildpunkts und die Größen der Projektion (in jeder Programmvariante); nur
        // die SCENE_DEPTH-Varianten kennen die Tiefenkopie, sonst scheitern scene-depth und scene-distance (die Regel
        // lässt sie nur dort zu).
        given.clip = uv_draw.view_projection * vec4(in_position, 1.0);
        given.projection = uv_draw.projection;
#ifdef SCENE_DEPTH
        given.scene_depth_bad = false;
#else
        given.scene_depth_bad = true;
#endif
        // Rohe Eckpunktfarbe und Bildschirm-UV (v nach unten wie die Texturzeile).
        given.vertex_color = in_program_vertex_color;
        given.screen_uv = gl_FragCoord.xy / uv_draw.screen.xy;
        if (frame != 0u) {
#ifdef TANGENTS
            given.basis = uv_program_frame(frame, in_normal, in_tangent, (int(material.mirror.z + 0.5) & 2) != 0, given.basis_bad);
#else
            given.basis_bad = true;
#endif
        }
#ifdef UV_SPECIALIZED
        // Spezialisiert: alle Programme des Teils als gerade Folge, je Karte ihr Ausgang (Konstanten der Pipeline).
        vec2 o0, o1, o2, o3;
        uint special_failed;
        // Die Teilkarten lesen an ihrer eigenen Koordinate, bis ein UV-Ausgang sie im Strom ersetzt.
        program_uv0 = base_uv; program_uv1 = normal_uv; program_uv2 = surface_uv;
        program_uv3 = strength_uv; program_uv4 = tint_uv; program_uv5 = glow_uv;
        uv_special_run(given, o0, o1, o2, o3, special_failed);
        program_kinds = uv_special_color;
        program_albedo = uv_special_albedo;
        program_emission = uv_special_emission;
        program_final = uv_special_final;
        program_surface = uv_special_surface;
        program_normal = uv_special_normal;
        base_uv = uv_special_pick(uv_special_map_0, base_uv, o0, o1, o2, o3);
        normal_uv = uv_special_pick(uv_special_map_1, normal_uv, o0, o1, o2, o3);
        surface_uv = uv_special_pick(uv_special_map_2, surface_uv, o0, o1, o2, o3);
        strength_uv = uv_special_pick(uv_special_map_3, strength_uv, o0, o1, o2, o3);
        tint_uv = uv_special_pick(uv_special_map_4, tint_uv, o0, o1, o2, o3);
        glow_uv = uv_special_pick(uv_special_map_5, glow_uv, o0, o1, o2, o3);
#ifdef UV_LIGHT_PROGRAMS
        // Das Lichtprogramm sieht dieselben Eingaben; seine Teilkarten liest es hier, im einheitlichen Ablauf mit
        // impliziten Ableitungen, an derselben wirksamen UV wie das Farbprogramm.
        if (uv_special_light != 0u) {
            uv_light_inputs = given;
            if ((uv_special_light_maps & 1u) != 0u) uv_light_map_0 = uv_program_map_texel(0u);
            if ((uv_special_light_maps & 2u) != 0u) uv_light_map_1 = uv_program_map_texel(1u);
            if ((uv_special_light_maps & 4u) != 0u) uv_light_map_2 = uv_program_map_texel(2u);
            if ((uv_special_light_maps & 8u) != 0u) uv_light_map_3 = uv_program_map_texel(3u);
            if ((uv_special_light_maps & 16u) != 0u) uv_light_map_4 = uv_program_map_texel(4u);
            if ((uv_special_light_maps & 32u) != 0u) uv_light_map_5 = uv_program_map_texel(5u);
        }
#endif
#else
        // Je Karte (Farbe, Normale, Oberfläche, Glanzstärke, Glanzfarbe, Emission) ohne Felder mit Index zur Laufzeit:
        // Nummer und Koordinate gehen über Fallunterscheidungen, die je Auftrag gleich ausgehen. Als siebter Durchgang
        // das Farbprogramm an den wirksamen Koordinaten der Karten: dieselbe Schleife, damit der Schritt des
        // Interpreters nur einmal im Shader steht (zwei Kopien verdoppelten Code und Spills).
        for (uint m = 0u; m < (uv_program_level != 0u ? 7u : 6u); m++) {
            uint slot = m < 6u ? uv_draw_slot(m) : uv_draw.color.x & 0xffffu;
            if (slot == 0u) continue;
            uint first = m;
            for (uint j = 0u; j < min(m, 6u); j++) {
                if (uv_draw_slot(j) == slot) {
                    first = j;
                    break;
                }
            }
            vec2 result;
            if (first < m) {
                result = uv_program_map(first, base_uv, normal_uv, surface_uv, strength_uv, tint_uv, glow_uv);
            } else {
                vec4 r0, r1, r2, r3, r4, r5, r6, r7;
                uint bad, head;
                uv_program_execute(slot, given, r0, r1, r2, r3, r4, r5, r6, r7, bad, head);
                bool failed;
                if (m < 6u) {
                    result = uv_program_result(head, r0, r1, r2, r3, r4, r5, r6, r7, bad, failed);
                } else {
                    // Ausgänge nach dem Ausgangswort: albedo, emission, final je mit seinem Fehlerergebnis.
                    for (uint k = 0u; k < 4u; k++) {
                        uint kind = (head >> (8u * k + 3u)) & 31u;
                        if ((kind < UV_OUT_ALBEDO || kind > UV_OUT_FINAL) && kind != UV_OUT_SURFACE
                            && kind != UV_OUT_NORMAL && kind != UV_OUT_NORMAL_WORLD) continue;
                        vec4 value = uv_program_output((head >> (8u * k)) & 7u, kind, r0, r1, r2, r3, r4, r5, r6, r7,
                                                       bad, failed);
                        program_kinds |= 1u << (kind - UV_OUT_ALBEDO);
                        if (kind == UV_OUT_ALBEDO) program_albedo = value;
                        else if (kind == UV_OUT_EMISSION) program_emission = value;
                        else if (kind == UV_OUT_FINAL) program_final = value;
                        else if (kind == UV_OUT_SURFACE) program_surface = value;
                        else program_normal = value;
                    }
                    continue;
                }
            }
            switch (m) {
            case 0u: base_uv = result; break;
            case 1u: normal_uv = result; break;
            case 2u: surface_uv = result; break;
            case 3u: strength_uv = result; break;
            case 4u: tint_uv = result; break;
            default: glow_uv = result; break;
            }
        }
#endif
        // Jetzt sind die Abtastungen des Materialprogramms fertig.
        if (program_dropped) discard;
    }
#endif
    vec4 base = MAP_TEXTURE(albedo, base_uv) * in_base_color;
#ifdef UV_PROGRAMS
    // Albedo ersetzt die Grundfarbe direkt nach dem Lesen; Ausstanzen, Nässe, PBR und alles Licht bleiben.
    if ((program_kinds & 1u) != 0u) base = program_albedo;
    // surface.w nennt die gesetzten Anteile (Bit 0 Rauheit, 1 Metall, 2 Deckkraft); ein
    // gescheiterter Ausgang trägt die Maske 0 und ändert nichts. Die Deckkraft ersetzt Alpha vor Ausstanzen und Mischen.
    uint program_parts = (program_kinds & 32u) != 0u ? uint(clamp(program_surface.w, 0.0, 7.0)) : 0u;
    if ((program_parts & 4u) != 0u) base.a = clamp(program_surface.z, 0.0, 1.0);
#endif
    if (material.surface.w == -2.0) {
        // Multiply bewahrt das schon beleuchtete Hautbild; Dunst schwächt die Wirkung ab.
#ifdef ATMOSPHERE
        vec3 alpha = base.a * air_transmission(in_position - lighting.camera_position.xyz);
#else
        vec3 alpha = vec3(base.a * fog_clear(length(in_position - lighting.camera_position.xyz)));
#endif
        out_color = vec4(mix(vec3(1.0), base.rgb, alpha), 1.0);
        out_surface = vec4(0.0);
        return;
    }
    // Ausgestanzt: Wo das Bild durchsichtig ist, gibt es die Fläche nicht (Laub, Gitter, Ketten). Gelesen wird der
    // wirksame Alphawert oben in base, auch die Deckkraft oder Maske eines Materialprogramms (Ausgang surface).
    float cut_off = material.surface.w;
    // Gerastert (Schwelle über 1): harter Test nach dem festen Raster, auch mit MSAA (Ausgabedeckung bleibt 1);
    // was bleibt, deckt mit Farbe und Tiefe.
    if (cut_off > 1.0) {
        if (dither_drops(base.a)) discard;
        cut_off = 0.0;
    }
#ifdef MSAA_TARGETS
    // Mit Alpha-to-Coverage statt des harten Tests ein geschärftes Alpha: um die Schwelle auf etwa einen
    // Bildpunkt verlaufend, sonst 0 oder 1 (ohne Schärfung würde Laub in der Ferne durchscheinend). Die Abdeckung der
    // Abtastungen folgt daraus; was gar nichts deckt, entfällt.
    if (cut_off > 0.0 && lighting.fog_range.w > 0.0) {
        msaa_coverage = clamp((base.a - cut_off) / max(fwidth(base.a), 1e-4) + 0.5, 0.0, 1.0);
        if (msaa_coverage <= 0.0) discard;
    } else
#endif
    if (cut_off > 0.0 && base.a < cut_off) discard;
#ifdef UV_PROGRAMS
    if ((program_kinds & 4u) != 0u) {
        // Final ist die ganze Farbe, ohne Licht, Schatten, Umgebung, Eigenleuchten und Nässe (wie Addierendes);
        // die Mischart bleibt die des Teils. Nebel nach der Regel: keiner, abschwächen wie Addierendes, voll wie Lichtes.
        uint fog_mode = (uv_draw.color.x >> 16u) & 3u;
        vec3 final_rgb = program_final.rgb;
        vec3 final_delta = in_position - lighting.camera_position.xyz;
        if (fog_mode == 1u) {
#ifdef ATMOSPHERE
            final_rgb = final_rgb * air_transmission(final_delta);
#else
            final_rgb = final_rgb * fog_clear(length(final_delta));
#endif
        } else if (fog_mode == 2u) {
            float final_away = length(final_delta);
            final_rgb = with_fog(final_rgb, final_delta / max(final_away, 1e-4), final_away);
        }
        // Screen (lightmap.y = 2): S + D·(1 − S) kehrt sich für S über 1 um; S bleibt deshalb in 0..1 (konstanter
        // Quellfaktor der Mischung, renderer.f90).
        if (material.lightmap.y > 1.5) {
            final_rgb = clamp(final_rgb, 0.0, 1.0);
        }
        out_color = vec4(final_rgb, program_final.a);
        out_surface = vec4(0.0);
        return;
    }
#endif
    // Screen (lightmap.y = 2) nimmt immer den Weg des Addierenden unten, auch unbeleuchtet: Nebel schwächt dort gegen
    // Schwarz ab, und Schwarz lässt bei Screen das Bild dahinter stehen.
    if (material.environment.z > 0.5 && material.lightmap.y < 1.5) {
        // Unlit: nur Grundfarbe, ohne Emission, Licht und Materialdunst; Alpha bleibt.
        #ifdef ATMOSPHERE
        vec3 delta = in_position - lighting.camera_position.xyz;
        out_color = vec4(with_fog(base.rgb, normalize(delta), length(delta)), base.a);
#else
        out_color = base;
#endif
        out_surface = vec4(0.0);
        return;
    }
    vec3 textured_emission = material.specular_maps.z > 0.5
        ? material.emissive.rgb * MAP_TEXTURE(emissive_map, glow_uv).rgb
        : material.emissive.rgb;
#define EMISSION_RGB textured_emission
#ifdef UV_PROGRAMS
    // Emission ersetzt das Eigenleuchten samt Faktor und Karte der Datei (lesbar über map 5), an derselben Stelle.
    bool program_emits = (program_kinds & 2u) != 0u;
    vec3 program_glow = program_emission.rgb;
#endif
    if (material.lightmap.y > 0.5) {
        // Addierend: Der Teil ist selbst Licht (Leuchtrahmen, Glanz, Lichtschein) und wird nicht beleuchtet; im
        // Schatten leuchtet er wie im Licht. Der Dunst schwächt ihn nur ab: Seine eigene Farbe hat
        // der Dunst schon dem Bild dahinter gegeben, zu dem dieser Teil dazukommt.
        #ifdef ATMOSPHERE
        vec3 clear = air_transmission(in_position - lighting.camera_position.xyz);
#else
        float clear = fog_clear(length(in_position - lighting.camera_position.xyz));
#endif
#ifdef UV_PROGRAMS
        if (program_emits) {
            out_color = vec4((base.rgb + program_glow) * clear, base.a);
        } else
#endif
        if (material.surface.z > 1.5) {
            out_color = vec4((base.rgb + EMISSION_RGB * MAP_TEXTURE(surface_map, surface_uv).a) * clear, base.a);
        } else {
            out_color = vec4((base.rgb + EMISSION_RGB) * clear, base.a);
        }
        // Screen: S + D·(1 − S) kehrt sich für S über 1 um (Eigenleuchten, HDR-Farben); S bleibt in 0..1 (konstanter
        // Quellfaktor der Mischung, renderer.f90).
        if (material.lightmap.y > 1.5) {
            out_color.rgb = clamp(out_color.rgb, 0.0, 1.0);
        }
        out_surface = vec4(0.0);
        return;
    }
    // Die Karte multipliziert die Werte des Materials; ohne eigene Karte ist sie weiß.
    vec4 mapped = MAP_TEXTURE(surface_map, surface_uv);
    float metallic = material.surface.x * mapped.b;
    float roughness = clamp(material.surface.y * mapped.g, 0.05, 1.0);
#ifdef UV_PROGRAMS
    // Rauheit und Metall aus dem Farbprogramm statt Faktor mal Karte.
    if ((program_parts & 1u) != 0u) roughness = clamp(program_surface.x, 0.05, 1.0);
    if ((program_parts & 2u) != 0u) metallic = clamp(program_surface.y, 0.0, 1.0);
#endif
    // Decals mit Rauheit, Metall oder Normale ändern die Fläche vor dem Licht (wie Unreals
    // DBuffer). material.mirror.y = 1 nur für deckende Teile der Welt, wenn ein solches Decal im Bild ist.
    vec4 decal_normal = vec4(0.0, 0.0, 0.0, 1.0);
    if (material.mirror.y > 0.5) {
        ivec2 decal_pixel = ivec2(gl_FragCoord.xy);
        vec4 decal_color = texelFetch(decal_layers, ivec3(decal_pixel, 0), 0);
        vec4 decal_surface = texelFetch(decal_layers, ivec3(decal_pixel, 2), 0);
        decal_normal = texelFetch(decal_layers, ivec3(decal_pixel, 1), 0);
        base.rgb = base.rgb * decal_color.a + decal_color.rgb;
        roughness = clamp(roughness * decal_surface.a + decal_surface.r, 0.05, 1.0);
        metallic = clamp(metallic * decal_surface.a + decal_surface.g, 0.0, 1.0);
    }
    // Nässe: Was nach oben zeigt, steht unter Wasser. Es wird glatt und etwas dunkler, wie eine regennasse Straße.
    float wet = lighting.shadow_settings.z * smoothstep(0.6, 0.9, normalize(in_normal).y);
    roughness = mix(roughness, 0.07, wet);
    base.rgb *= 1.0 - 0.35 * wet;
    float alpha = roughness * roughness;
    diffuse_model = int(material.emissive.w + 0.5);
    diffuse_roughness = roughness;

    // Metalle haben keinen stumpfen Anteil und spiegeln in ihrer Farbe; Nichtmetalle spiegeln farblos zu 4 %, wenn
    // das Material nichts anderes sagt (material.specular: gefärbt, schwächer oder gar nicht). Der Faktor des
    // Materials begrenzt beim Nichtmetall auch den Glanz bei streifendem Blick (f90); beim Metall bleibt er 1.
    vec3 diffuse_color = base.rgb * (1.0 - metallic);
    vec3 f0;
    float f90;
    if (material.specular_maps.x > 0.5 || material.specular_maps.y > 0.5) {
        float strength = material.specular.a;
        if (material.specular_maps.x > 0.5) strength *= MAP_TEXTURE(specular_map, strength_uv).a;
        vec3 specular_color = material.specular.rgb;
        if (material.specular_maps.y > 0.5) specular_color *= MAP_TEXTURE(specular_color_map, tint_uv).rgb;
        f0 = mix(min(vec3(0.04) * specular_color, vec3(1.0)) * strength, base.rgb, metallic);
        f90 = 1.0 - (1.0 - strength) * (1.0 - metallic);
    } else {
        f0 = mix(material.specular.rgb, base.rgb, metallic);
        f90 = 1.0 - (1.0 - material.specular.a) * (1.0 - metallic);
    }

    vec3 n = normalize(in_normal);
    if (material.surface.z > 0.5) n = mapped_normal(n, in_position, normal_uv);
#ifdef UV_PROGRAMS
    // Die Normale im Tangentenraum aus dem Farbprogramm (wie Unreal), statt der Karte; ein
    // gescheiterter Ausgang (0, 0, 0) lässt die Normale der Engine stehen.
    if ((program_kinds & 64u) != 0u && dot(program_normal.xyz, program_normal.xyz) > 1e-12)
        n = tangent_normal(normalize(in_normal), in_position, normal_uv, program_normal.xyz);
    // Die Normale in der Welt aus dem Farbprogramm (Godots NORMAL, Unity „Fragment Normal Space: World“), normiert
    // und ohne Tangentenbasis, also auch auf Teilen ohne Tangenten und UV; (0, 0, 0) lässt die Normale der Engine. Vor
    // dem Normieren durch den größten Betrag geteilt: Auch sehr kurze gültige Richtungen wirken. Keine Korrektur nach
    // der Richtung: Die Engine zeichnet keine Rückseiten (zweiseitige Teile tragen Rückseitenkopien mit gewendeter
    // Normale), also wendet sich eine Weltnormale aus der Normale des Teils dort von selbst.
    if ((program_kinds & 128u) != 0u) {
        vec3 given_world = program_normal.xyz;
        float largest = max(max(abs(given_world.x), abs(given_world.y)), abs(given_world.z));
        if (largest > 0.0 && !isinf(largest)) n = normalize(given_world / largest);
    }
#endif
    // Die Normale der Decals (Summe in der Welt) mit dem Rest der Fläche gemischt.
    if (material.mirror.y > 0.5 && decal_normal.a < 1.0)
        n = normalize(n * decal_normal.a + (decal_normal.rgb * 2.0 - (1.0 - decal_normal.a)));
    vec3 v = normalize(lighting.camera_position.xyz - in_position);
    // Verdeckung aus R der Oberflächenkarte (glTF occlusionTexture, material.mirror.z): nur wenn die Datei eine
    // solche Karte nennt, ihre Stärke über 0 liegt (0 schaltet sie ab) und R nicht
    // schon der prozedurale Modus liest (Wächter wie im Lichtkartenzweig). Ohne Karte bleibt material_ao falsch,
    // und jede Stelle unten rechnet ohne Verdeckung; auch keine Multiplikation mit 1.
    bool material_ao = (int(material.mirror.z + 0.5) & 1) != 0 && material.mirror.w > 0.0 && material.surface.z <= 1.5;
    float ao = 1.0;
    float specular_ao = 1.0;
    if (material_ao) {
        ao = mix(1.0, clamp(mapped.r, 0.0, 1.0), clamp(material.mirror.w, 0.0, 1.0));
        // Glanzverdeckung nach Lagarde/Frostbite: Exponent mit dem quadrierten alpha (Rauheit² aus 1413).
        float n_dot_view = clamp(dot(n, v), 0.0, 1.0);
        specular_ao = clamp(pow(max(n_dot_view + ao, 0.0), exp2(-16.0 * alpha - 1.0)) - 1.0 + ao, 0.0, 1.0);
    }
    if (material.coat.z > 0.0) {
        // Die Richtung der Rillen folgt der ersten Texturkoordinate, um die Drehung des Materials gedreht; sie
        // ergibt sich wie bei der Normalenkarte aus den Änderungen von Ort und Koordinate zwischen Bildpunkten.
        vec3 dp1 = dFdx(in_position);
        vec3 dp2 = dFdy(in_position);
        vec2 duv1 = dFdx(uv);
        vec2 duv2 = dFdy(uv);
        vec3 tangent = cross(dp2, n) * duv1.x + cross(n, dp1) * duv2.x;
        tangent -= n * dot(n, tangent);
        if (dot(tangent, tangent) > 1e-12) {
            tangent = normalize(tangent);
            grain = normalize(tangent * cos(material.coat.w) + cross(n, tangent) * sin(material.coat.w));
            grain_strength = material.coat.z;
        }
    }

    bool extended = material.scatter.a > 0.0 || material.coat.x > 0.0 || dot(material.sheen.rgb, vec3(1.0)) > 0.0;
    vec3 color;
    if (material.lightmap.x > 0.0) {
        // Die Lichtkarte ist das ganze feste Licht dieser Fläche samt Schatten, so wie es vorberechnet wurde: Sonne,
        // Himmel und Messpunkte kämen doppelt. Lampen kommen unten weiter dazu.
        color = diffuse_color * texture(light_map, in_light_uv).rgb * material.lightmap.x;
        // Ohne Angabe (sheen.w 0) bleibt der Ausdruck unangetastet; auch keine Multiplikation mit 1.
        if (material.sheen.w > 0.0) {
            bool occlusion = material.sheen.w >= 2.0;
            float strength = material.sheen.w - (occlusion ? 2.0 : 0.0);
            if (strength > 0.0 && material.surface.z > 0.5) {
                color *= mix(1.0, lightmap_relief(n, normalize(in_normal)), strength);
            }
            // Der prozedurale Modus (>1.5) bringt seine Verdeckung selbst mit (color *= mapped.r hinter diesem
            // Block). Niemals zweimal anwenden.
            if (occlusion && material.surface.z <= 1.5) color *= mix(1.0, clamp(mapped.r, 0.25, 1.0), material.mirror.w);
        }
        if (material.surface.z > 1.5) color *= mix(1.0, mapped.r, material.mirror.w);
    } else if (diffuse_model == DIFFUSE_FIXED) {
        // Feste Pipeline (Direct3D 7/8, MODULATE2X): Jedes Licht trägt in Bildschirmwerten (Gamma-Raum)
        // clamp(Abfall · n·l, 0, 1) · Farbe bei, Lambert ohne Glanz; Punktlichter fallen linear zwischen nah und
        // fern ab. Die Summe mit der Umgebung wird auf 2 begrenzt, das Bild ist die Textur (Bildschirmwert) mal
        // dieser Summe, danach linear weiter. Eigenleuchten ab 1 in allen Kanälen zeigt nur die Textur.
        vec3 total = area_ambient;
        bool shaded = receives_shadows();
            float sun_lit;
            sun_lit = (shaded ? sunlight(in_position, n) : 1.0) * cloud_shadow(in_position);
            total += clamp(dot(n, lighting.sun_direction.xyz), 0.0, 1.0) * area_sun * sun_lit;
        int cell_base, cell_records;
        int count = lamp_count(in_position, cell_base, cell_records);
        // Nur Flächen ohne Lichtkarte erreichen diese Schleife: Mit Karte gilt oben der Lichtkarten-Zweig und danach
        // die gemeinsame Schleife weiter unten (dort bleiben die gebackenen Lichter aus).
        // Die Prüfung je Licht nur, wenn ein Licht der Reihe Ebenen auslässt (lamps.glsl) oder die Entity keine
        // Ebene hat (dann wirkt keines). Die Schleife ohne Prüfung zuerst: so gemessen 0,02 ms schneller (Lage des Codes).
        uint layers = lamp_layer_word(entity_light_layers());
        if (!lamp_layers_listed() && layers != 0u)
            fixed_lamps(total, count, cell_base, cell_records, layers, false, shaded, n);
        else
            fixed_lamps(total, count, cell_base, cell_records, layers, true, shaded, n);
        // Eigenleuchten ab 1 in allen Kanälen: nur die Textur (Faktor 1 statt der Summe).
        if (all(greaterThanEqual(EMISSION_RGB, vec3(1.0)))) total = vec3(1.0);
        color = fixed_srgb_decode(fixed_srgb_encode(base.rgb) * clamp(total, 0.0, 2.0));
        vec3 from_camera = in_position - lighting.camera_position.xyz;
        float away = length(from_camera);
        color = with_fog(color, from_camera / max(away, 1e-4), away);
        // Die feste Pipeline kennt keinen Glanz: Glanzanteil und Glätte 0, nichts für die Spiegelungen im Bildraum.
        // Die Normale braucht das zweite Ziel trotzdem: Decals lesen dort, wohin die Fläche zeigt (mit 0 läge sie
        // nach unten, und ein Decal an der Wand fiele weg).
        out_color = vec4(color, base.a);
        vec3 folded_fixed = n / (abs(n.x) + abs(n.y) + abs(n.z));
        vec2 packed_fixed = folded_fixed.y >= 0.0 ? folded_fixed.xz
            : (1.0 - abs(folded_fixed.zx)) * vec2(folded_fixed.x >= 0.0 ? 1.0 : -1.0, folded_fixed.z >= 0.0 ? 1.0 : -1.0);
        out_surface = vec4(packed_fixed * 0.5 + 0.5, 0.0, 0.0);
        return;
    } else {
    // Umgebungslicht kommt gleichmäßig aus allen Richtungen: Davon spiegelt eine Fläche den Anteil f0, gleich wie
    // rau sie ist; den Rest streut sie in ihrer stumpfen Farbe. Mit Verdeckung zählt der stumpfe Anteil sie
    // gedämpft, der glänzende mit der Glanzverdeckung.
    if (material_ao) {
        color = area_ambient * (diffuse_color * ao + f0 * specular_ao);
    } else {
        color = area_ambient * (diffuse_color + f0);
    }
    bool with_sky = lighting.sky_zenith.w > 0.5;
    bool with_probes = lighting.probe_origin.w > 0.5;
    if (with_sky || with_probes) {
        // Mit Himmel kommt Licht je nach Richtung in anderer Farbe: Stumpfes nimmt den Mittelwert über seine
        // Halbkugel, Glattes spiegelt den Himmel in der Richtung, in die der Blick abprallt. Je rauer die Fläche,
        // desto verwaschener das Spiegelbild, bis nur der Mittelwert bleibt. Streifend spiegelt alles stärker.
        vec3 open_sky = with_sky ? sky_irradiance(n) : vec3(0.0);
        // Nennt der Bereich das Umgebungslicht, ersetzt es das Himmelslicht stumpfer Flächen; Spiegelungen
        // des Himmels bleiben.
        vec3 around = area_sky_share < 1.0 ? open_sky * area_sky_share : open_sky;
        // Wie viel vom Himmel hier zu sehen ist; damit spiegeln Flächen im Inneren nicht den hellen Himmel.
        float seen = 1.0;
        if (with_probes) {
            // Vorberechnetes Licht ersetzt den offenen Himmel: Es kennt Verdeckung und zurückgeworfenes Licht.
            float inside;
            vec3 baked;
            if (lighting.probe_counts.w > 0.5) {
                baked = probe_field_light(in_position, n, normalize(in_normal) * (dot(in_normal, v) < 0.0 ? -1.0 : 1.0), v, inside);
            } else {
                baked = probe_light(in_position, n, inside);
            }
            around = mix(area_sky_share < 1.0 ? open_sky * area_sky_share : open_sky, baked, inside);
            float sky_level = dot(open_sky, vec3(0.3333));
            float least_sky=1e-3;
            if (sky_level > least_sky) seen = mix(1.0, clamp(dot(baked, vec3(0.3333)) / sky_level, 0.0, 1.0), inside);
        }
        vec3 mirrored = with_sky ? mix(sky_gradient(reflect(-v, n)), open_sky, roughness) * seen : around;
        float grazing = pow(1.0 - max(dot(n, v), 0.0), 5.0);
        vec3 reflectance = f0 + (max(vec3((1.0 - roughness) * f90), f0) - f0) * grazing;
        if (material_ao) {
            // Stumpf nimmt die Verdeckung, Himmel und Messpunkte die Glanzverdeckung.
            color += around * diffuse_color * (1.0 - reflectance) * ao + mirrored * reflectance * specular_ao;
        } else {
            color += around * diffuse_color * (1.0 - reflectance) + mirrored * reflectance;
        }
        // Der Klarlack spiegelt den Himmel scharf, streifend stärker; Samt schimmert im Licht der Umgebung.
        if (material.coat.x > 0.0 && with_sky) {
            vec3 sharp = mix(sky_gradient(reflect(-v, n)), open_sky, material.coat.y);
            if (material_ao) {
                color += material.coat.x * (0.04 + 0.96 * grazing) * sharp * seen * specular_ao;
            } else {
                color += material.coat.x * (0.04 + 0.96 * grazing) * sharp * seen;
            }
        }
        if (material_ao) {
            color += material.sheen.rgb * pow(1.0 - max(dot(n, v), 0.0), 4.0) * around * 0.5 * ao;
        } else {
            color += material.sheen.rgb * pow(1.0 - max(dot(n, v), 0.0), 4.0) * around * 0.5;
        }
        // Streuung lässt auch das Umgebungslicht von der anderen Seite durch.
        if (material.scatter.a > 0.0 && with_sky) {
            vec3 behind = area_sky_share < 1.0 ? sky_irradiance(-n) * area_sky_share : sky_irradiance(-n);
            if (material_ao) {
                color += diffuse_color * material.scatter.rgb * material.scatter.a * 0.3 * behind * seen * ao;
            } else {
                color += diffuse_color * material.scatter.rgb * material.scatter.a * 0.3 * behind * seen;
            }
        }
    }
    // Nur ausdrücklich prozedurale Karten: Höhenverdeckung auf Umgebung, nicht auf direktes Licht.
    if (material.surface.z > 1.5) color *= mix(1.0, mapped.r, material.mirror.w);
    bool shaded = receives_shadows();
    float sun_clouds = cloud_shadow(in_position);
    float sun_lit;
    sun_lit = (shaded ? sunlight(in_position, n) : 1.0) * sun_clouds;
    color += LIGHT_SHADE(n, v, lighting.sun_direction.xyz, area_sun, diffuse_color, f0, f90, alpha) * sun_lit;
    if (extended) {
        vec3 through;
        color += beyond(n, v, lighting.sun_direction.xyz, area_sun, diffuse_color, through) * sun_lit;
        // Was durchscheint, kommt von der anderen Seite: Dort entscheidet der Schatten. Ein Blatt lässt die Sonne
        // durch, ein Kopf nicht (seine besonnte Seite liegt weit davor in der Schattenkarte).
        if (dot(through, vec3(1.0)) > 0.0) {
            color += through * (shaded ? sunlight(in_position, -n) : 1.0) * sun_clouds;
        }
    }
    }

    // Punktlichter und Strahler: nur die der Zelle, in der der Bildpunkt liegt (lamps.glsl). Ein Licht, das schon in
    // der Lichtkarte steckt, lässt diese Fläche aus: Die Karte trägt es, sonst zählte es doppelt (samt Glanz
    // und Durchscheinen). Ohne Lichtkarte (Figuren, Deko, bewegte Türen) rechnet es voll.
    bool lightmapped = material.lightmap.x > 0.0;
    int cell_base, cell_records;
    int count = lamp_count(in_position, cell_base, cell_records);
    // Lichtebenen wie in der festen Pipeline (fixed_lamps).
    uint layers = lamp_layer_word(entity_light_layers());
    if (lamp_layers_listed() || layers == 0u)
        surface_lamps(color, count, cell_base, cell_records, layers, true, lightmapped, extended, n, v, diffuse_color,
                      f0, f90, alpha);
    else
        surface_lamps(color, count, cell_base, cell_records, layers, false, lightmapped, extended, n, v, diffuse_color,
                      f0, f90, alpha);

    if (material.environment.x > 0.0) {
        // Umgebungskarte: nach allem Licht (auch dem einer Lichtkarte), vor Eigenleuchten und Dunst. Als Glanz kommt
        // sie dazu, gleich wie hell die Fläche beleuchtet ist; „mal 2“ färbt die beleuchtete Farbe (ein mittleres
        // Grau der Karte lässt sie, wie sie ist, Helleres hellt auf, Dunkleres dunkelt ab).
        // An der einen Richtung, an der die Karte zusammenläuft (senkrecht nach unten), springen die Koordinaten
        // von Bildpunkt zu Bildpunkt: Mit begrenzten Ableitungen liest die Karte dort ihren Rand statt des Mittels
        // des ganzen Bilds (das war als heller Punkt unter jeder Kugel zu sehen).
        vec2 around_uv = environment_uv(reflect(-v, n));
        vec3 surroundings = textureGrad(environment_map, around_uv, clamp(dFdx(around_uv), -0.03, 0.03),
                                        clamp(dFdy(around_uv), -0.03, 0.03)).rgb;
        if (material.environment.y > 0.5) {
            if (material_ao) {
                color = mix(color, color * surroundings * 2.0, material.environment.x * specular_ao);
            } else {
                color = mix(color, color * surroundings * 2.0, material.environment.x);
            }
        } else {
            if (material_ao) {
                color += surroundings * (material.environment.x * specular_ao);
            } else {
                color += surroundings * material.environment.x;
            }
        }
    }
#ifdef UV_PROGRAMS
    if (program_emits) {
        color += program_glow;
    } else
#endif
    if (material.surface.z > 1.5) {
        color += EMISSION_RGB * mapped.a;
    } else {
        color += EMISSION_RGB;
    }
    vec3 from_camera = in_position - lighting.camera_position.xyz;
    float away = length(from_camera);
    color = with_fog(color, from_camera / max(away, 1e-4), away);
    // Die Deckkraft wirkt nur in der Pipeline mit Blending; die deckende ignoriert sie.
    out_color = vec4(color, base.a);
    // Normale als Punkt auf einem aufgeklappten Oktaeder (zwei Zahlen von 0 bis 1).
    vec3 folded = n / (abs(n.x) + abs(n.y) + abs(n.z));
    vec2 packed = folded.y >= 0.0 ? folded.xz : (1.0 - abs(folded.zx)) * vec2(folded.x >= 0.0 ? 1.0 : -1.0, folded.z >= 0.0 ? 1.0 : -1.0);
    // Für die Spiegelungen im Bildraum zählt die glattere der beiden Schichten. reflect.frag rechnet mit einem Glanz,
    // der streifend auf 1 steigt, und nimmt das Quadrat der Glätte als Stärke: Ein Material, dessen Glanz streifend
    // nur f90 erreicht, nennt deshalb seinen Glanzanteil geteilt durch f90 und seine Glätte mal Wurzel aus f90. Das
    // ergibt dort genau f0 + (f90 - f0) mal Schlick, und ohne Glanz (f90 0) spiegelt nichts.
    float mirror_share;
    float mirror_gloss;
    mirror_share = f90 > 0.0 ? dot(f0, vec3(0.2126, 0.7152, 0.0722)) / f90 : 0.0;
    mirror_gloss = sqrt(f90);
    float surface_share = max(mirror_share, 0.04 * material.coat.x);
    if (material_ao && specular_ao < 1.0) surface_share = pack_reflection_surface(surface_share, specular_ao);
    out_surface = vec4(packed * 0.5 + 0.5, surface_share,
                       max((1.0 - roughness) * mirror_gloss, material.coat.x * (1.0 - material.coat.y)));
}

#ifdef MSAA_TARGETS
#undef main
// Helle Werte vor dem Auflösen gestaucht (msaa_compress.glsl; Gewicht 0 lässt die Farbe, wie sie ist).
#include "msaa_compress.glsl"
void main() {
    out_surface = vec4(0.0);
    msaa_coverage = 1.0;
    msaa_shade();
    out_color.rgb = msaa_compress(out_color.rgb);
    // Alpha-to-Coverage: Das Alpha des ersten Ziels bestimmt, welche Abtastungen aller Ziele der Bildpunkt deckt.
    if (lighting.fog_range.w > 0.0) out_color.a = msaa_coverage;
    uint low = packHalf2x16(out_surface.xy);
    uint high = packHalf2x16(out_surface.zw);
    out_surface_bits = uvec4(low & 0xFFFFu, low >> 16, high & 0xFFFFu, high >> 16);
    out_depth_bits = floatBitsToUint(gl_FragCoord.z);
}
#endif
