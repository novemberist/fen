#version 450

layout(location = 0) in vec3 in_position;
layout(location = 1) in vec3 in_normal;
layout(location = 2) in vec2 in_uv;
// Pro Exemplar: die Nummer der Matrix, die gilt. Mit SKINNED (build.sh übersetzt die Datei ein zweites Mal so) ist es
// die erste Gelenkmatrix des Exemplars, und jeder Eckpunkt mischt bis zu vier Gelenke nach Gewicht.
layout(location = 3) in uint in_entity;
#ifdef SKINNED
layout(location = 4) in vec4 in_joints;
layout(location = 5) in vec4 in_weights;
#endif

layout(location = 0) out vec3 out_normal;
layout(location = 1) out vec2 out_uv;
layout(location = 2) out vec4 out_base_color;
layout(location = 3) out vec3 out_position;
layout(location = 4) out vec2 out_light_uv;
// 1: Auf dieses Exemplar fallen keine Schatten (set_shadow_receive; steht in der letzten Zeile seiner Matrix). Dazu
// kommt das Doppelte des Lichtebenen-Werts der Entity (entities.f90, light_layer_code); mesh.frag trennt beides.
layout(location = 5) flat out float out_shadeless;
// Überblenden der Detailstufen: 0 alles zeichnen; positiv: Anteil, der von diesem Exemplar bleibt (die feinere Stufe
// oder wer an seiner Sichtweite ausblendet); negativ: der Anteil der anderen Stufe, dieses Exemplar zeichnet den Rest.
layout(location = 6) flat out float out_fade;
#ifdef TANGENTS
layout(location = 7) out vec4 out_tangent;
#endif
#ifdef MATERIAL_UVS
// Texturkoordinaten der Materialkarten (morph.glsl, map_uvs).
layout(location = 8) out vec4 out_map_uv[3];
#endif
#ifdef UV_PROGRAMS
// Eingaben der UV-Programme (morph.glsl, program_inputs): UV1 und UV2 roh, wirksame Farbe und Normale; interpoliert
// wie jede andere Eingabe, ohne Normieren oder Materialfaktor.
layout(location = 11) out vec4 out_program_layers;
layout(location = 12) out vec4 out_program_color;
layout(location = 13) out vec3 out_program_normal;
// Ergebnisse der Eckpunktprogramme des Teils: volle Vierer, perspektivisch korrekt interpoliert wie jede
// andere Eingabe.
layout(location = 14) out vec4 out_program_vertex[4];
// Ort des Eckpunkts im Raum des Modells (nach Morphs, vor Haut und Matrix) für `object`.
layout(location = 19) out vec3 out_program_object;
// Rohe Eckpunktfarbe COLOR_0 für `vertex-color` (ohne (1, 1, 1, 1)).
layout(location = 20) out vec4 out_program_vertex_color;
#endif

// SDL3 GPU erwartet Speicher-Buffer des Vertex-Shaders in Set 0 und seine Uniform-Buffer in Set 1.
layout(std430, set = 0, binding = 0) readonly buffer Transforms {
    mat4 model[];
} transforms;

layout(set = 1, binding = 0) uniform Draw {
    mat4 view_projection;
    vec4 base_color;
    vec4 wind;      // Grundströmung x und z, Böen von 0 bis 1, Weg, den die Böen schon gezogen sind
    // x: wie stark sich die Exemplare im Wind neigen (Bewuchs; 0: gar nicht), y: Stand des Zitterns,
    // z: Entfernung, in der Bewuchs ganz verschwunden ist (0: kein Ausblenden), w: Kehrwert der Strecke davor,
    // über die er ausdünnt
    vec4 sway;
    vec4 eye;       // Ort der Kamera; w: Nummer des Modells dieses Auftrags (für das Überblenden der Detailstufen)
    // Bewuchs: x wie stark sich die Exemplare in Helligkeit und Farbton unterscheiden, y wie stark ihr Fuß
    // abgedunkelt ist, z bis in welche Höhe (für ein Exemplar der Größe 1); w: Höhe des Modells (für Größe 1), wenn
    // es sich als Ganzes im Wind wiegt (Bäume), sonst 0
    vec4 nature;
} draw;

#include "morph.glsl"
#include "noise.glsl"

#ifdef UV_PROGRAMS
// UV-Programme im Eckpunkt: derselbe Vorrat und derselbe Block UvDraw wie im Fragment (mesh.frag), hinter
// Transforms/Extras und Draw/Morph.
layout(std430, set = 0, binding = 2) readonly buffer UvPrograms {
    uvec4 word[];
} uv_programs;

layout(set = 1, binding = 2) uniform UvDraw {
    uvec4 maps;      // wie in mesh.frag; w: Uhrmaske (Bits 0..15)
    vec4 clocks[3];  // Werte der Uhren der Maske, aufsteigend
    uvec4 vertices;  // Platz (1..256, 0 keins) des Eckpunktprogramms je Ergebnis 0..3, ab Bit 16 dessen Ausgang
    uvec4 color;     // Farbprogramm (liest nur mesh.frag)
    vec4 params[4];  // Materialparameter (param 0..3)
    vec4 dynamic[3]; // Zusätzliche Materialvierer je Entity (dyn 0..2), Vorgabe null
    // Projektion mal Blick und die Größen der Projektion (near, far, aspect, 0); clip und projection gibt es nur im
    // Fragment, hier stehen die Werte nur, damit der Block in beiden Stufen gleich bleibt.
    mat4 view_projection;
    vec4 projection;
    vec4 screen;     // Größe des Bildes (screen-uv, nur im Fragment)
} uv_draw;

uvec4 uv_program_word(uint index) {
    return uv_programs.word[index];
}

float uv_program_clock(uint clock) {
    uint at = uint(bitCount(uv_draw.maps.w & 0xffffu & ((1u << clock) - 1u)));
    return uv_draw.clocks[at / 4u][at % 4u];
}

#ifdef UV_SPECIALIZED
float uv_program_value(uint at) {
    return uv_draw.clocks[at / 4u][at % 4u];
}
// Platz des Eckpunktprogramms zur Auswahl 9..12 (Ergebnis 1..4), auf 16 Bit maskiert (darüber der Ausgang).
uint uv_program_slot(uint selector) {
    return uv_draw.vertices[min(selector - 9u, 3u)] & 0xffffu;
}
#define UV_SPECIAL_VERTEX
#endif

// Abhängige Abtastung gibt es nur im Fragment (der Prüfer weist sample im Eckpunkt ab): nie gerufen.
vec4 uv_program_sample(uint map, vec2 at) {
    return vec4(0.0);
}

// Teilkarten (map) gibt es ebenso nur im Fragment: nie gerufen.
vec4 uv_program_map_texel(uint map) {
    return vec4(0.0);
}

// Materialparameter des Auftrags (Eckpunktprogramme der Materialregel).
vec4 uv_program_param(uint k) {
    return uv_draw.params[k & 3u];
}

// Zusätzlicher Materialvierer k (0..2) des Auftrags (dyn k); Vorgabe null.
vec4 uv_program_dyn(uint k) {
    return uv_draw.dynamic[k % 3u];
}

// Würfel gibt es nur im Fragment (der Prüfer weist cube und cube-bias im Eckpunkt ab): nie gerufen.
vec4 uv_program_cube(uint slot, vec3 direction) {
    return vec4(0.0);
}

vec4 uv_program_cube_bias(uint slot, vec3 direction, float bias_value) {
    return vec4(0.0);
}

// Szenentiefe gibt es nur im Fragment (die Stufen der Operation): nie gerufen.
vec4 uv_program_scene_depth(vec2 at) {
    return vec4(0.0);
}

// scene-distance gibt es nur im Fragment: nie gerufen.
float uv_program_scene_distance() {
    return 0.0;
}

// Rohes Attribut _MP_k des Eckpunkts (morph.glsl) und die lineare Modellmatrix, mit der er in die Welt geht (main
// setzt sie vor run_vertex_programs: Exemplar, bei Knoten samt Knoten; Haut nur mit skin-direction, siehe unten).
vec4 uv_program_attribute(uint k) {
    return program_attribute(k);
}

mat3 program_model = mat3(0.0);
// Haut im Modellraum; die Gelenkmatrizen enthalten die äußere Weltbasis bereits.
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
#ifdef UV_SPECIALIZED
#include "uv_program_special.glsl"
#endif

// Rechnet die Eckpunktprogramme des Teils an diesem Eckpunkt; Eingaben roh wie im Fragment (Texturkoordinaten UV0,
// UV1/UV2, wirksame Farbe und Normale), view ist der Ort des Eckpunkts in der Welt minus Kamera.
void run_vertex_programs(vec4 layers, vec4 color, vec3 normal, vec3 world, vec3 object, vec3 world_normal) {
    UvProgramInputs given;
    given.uv[0] = in_uv;
    given.uv[1] = layers.xy;
    given.uv[2] = layers.zw;
    given.color = color;
    given.normal = normal;
    given.view = world - draw.eye.xyz;
    given.vertex[0] = vec4(0.0);
    given.vertex[1] = vec4(0.0);
    given.vertex[2] = vec4(0.0);
    given.vertex[3] = vec4(0.0);
    given.vertex_bad = 0u;
    given.basis = mat3(0.0);
    given.basis_bad = false;
    given.base_color = vec4(0.0);
    // Clip, projection und die Tiefenkopie gibt es nur im Fragment; im Eckpunkt scheitern sie (die Stufen der
    // Operation weisen sie ab, kein gültiges Programm liest sie hier).
    given.clip = vec4(0.0);
    given.projection = vec4(0.0);
    given.scene_depth_bad = true;
    given.object = object;
    given.world = world;
    given.world_normal = world_normal;
    // Rohe Eckpunktfarbe; die Bildschirm-UV gibt es nur im Fragment.
    given.vertex_color = vertex_color();
    given.screen_uv = vec2(0.0);
    vec4 o0 = vec4(0.0), o1 = vec4(0.0), o2 = vec4(0.0), o3 = vec4(0.0);
    uint failed = 0u;
#ifdef UV_SPECIALIZED
    uv_special_vertex_run(given, o0, o1, o2, o3, failed);
#else
    // Je Ergebnis sein Programm; ein Platz, den ein früheres Ergebnis schon nennt, rechnet nicht noch einmal. Die
    // Plätze sind je Auftrag gleich: Schleife und Verzweigungen sind einheitlich.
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
#endif
    out_program_vertex[0] = o0;
    out_program_vertex[1] = o1;
    out_program_vertex[2] = o2;
    out_program_vertex[3] = o3;
}
#endif

// Wie stark der Wind am Ort (x, z) von der Grundströmung abweicht, von -1 bis 1: dieselbe Formel wie gust in
// src/scene/wind.f90.
float gust(vec2 place) {
    float speed = length(draw.wind.xy);
    if (speed < 1e-4) return 0.0;
    vec2 along = draw.wind.xy / speed;
    float run = dot(along, place) - draw.wind.w;
    float across = along.x * place.y - along.y * place.x;
    return 0.5 * sin(0.045 * run) + 0.3 * sin(0.13 * run + 0.05 * across + 1.7)
         + 0.2 * sin(0.37 * run - 0.11 * across + 4.1);
}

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
    vec3 position = in_position;
    vec3 normal = in_normal;
    apply_morphs(in_entity, position, normal);
    // Die letzte Zeile der Matrix zählt nicht mit: Bei Bewuchs steht dort der Rang des Exemplars.
    vec4 world = vec4((model * vec4(position, 1.0)).xyz, 1.0);
#ifndef SKINNED
    if (draw.sway.z > 0.0) {
        // Bewuchs dünnt in die Ferne aus: Jedes Exemplar hat einen Rang von 0 bis 1 in seiner Zelle und schrumpft
        // in den Boden, sobald der Anteil, der in seiner Entfernung noch stehen soll, unter diesen Rang fällt.
        vec3 foot = model[3].xyz;
        float share = clamp((draw.sway.z - distance(foot, draw.eye.xyz)) * draw.sway.w, 0.0, 1.0);
        // Über ein Band von 0,12 im Rang wächst es von nichts auf volle Größe (dieselbe Zahl wie FADE_BAND in
        // src/scene/scatter.f90, wo danach bemessen wird, wie viele Exemplare einer Zelle ins Bild kommen).
        float grown = clamp((share * 1.12 - model[0][3]) / 0.12, 0.0, 1.0);
        world.xyz = foot + (world.xyz - foot) * grown;
    }
    if (draw.sway.x > 0.0) {
        // Bewuchs im Wind: Je höher ein Punkt über dem Fuß seines Exemplars liegt, desto weiter neigt er sich mit
        // dem Wind, stärker in einer Bö; dazu zittert jedes Exemplar ein wenig für sich. Der Fuß bleibt stehen.
        vec3 foot = model[3].xyz;
        float height = max(world.y - foot.y, 0.0);
        float speed = length(draw.wind.xy);
        float strength = speed * (1.0 + draw.wind.z * gust(foot.xz));
        float own = noise_growth_phase(foot.xz) * 6.2832;
        float flutter = sin(draw.sway.y + own) * 0.25 * min(speed, 8.0) / 8.0;
        // Die Neigung wächst mit dem Wind, aber immer langsamer: Auch im Sturm legt sich ein Halm nicht flach.
        // Ein Halm neigt sich geradlinig mit der Höhe; ein Baum biegt sich, unten kaum und oben am meisten.
        float bend = height;
        if (draw.nature.w > 0.0) bend = height * height / max(draw.nature.w * length(model[1].xyz), 0.05);
        float lean = draw.sway.x * bend * (0.7 * (1.0 - exp(-0.055 * strength)) + flutter * min(height, 1.0) * 0.6);
        vec2 toward = speed > 1e-4 ? draw.wind.xy / speed : vec2(1.0, 0.0);
        world.xz += toward * lean;
        // Wer sich neigt, wird dabei nicht länger.
        world.y -= 0.5 * lean * lean / max(height, 0.05);
    }
#endif
    vec3 tint = vec3(1.0);
#ifndef SKINNED
    if (draw.sway.z > 0.0 && (draw.nature.x > 0.0 || draw.nature.y > 0.0)) {
        // Bewuchs sieht gesät aus, wenn jedes Exemplar dieselbe Farbe hat und hell bis zum Boden reicht. Jedes
        // bekommt deshalb aus seinem Ort eine eigene Helligkeit und einen Stich ins Gelbliche (trockener), und sein
        // Fuß ist dunkler: Dort unten liegt in Wirklichkeit der Schatten der Nachbarn.
        vec3 foot = model[3].xyz;
        float bright = noise_growth_brightness(foot.xz);
        float dry = noise_growth_dryness(foot.xz);
        tint = vec3(1.0 + 0.5 * draw.nature.x * (bright - 0.5));
        tint *= mix(vec3(1.0), vec3(1.16, 1.02, 0.72), 0.7 * draw.nature.x * dry * dry);
        // Die Höhe über dem Ursprung des Modells, also unabhängig davon, wie groß das Exemplar ist.
        float rise = clamp(in_position.y / max(draw.nature.z, 0.01), 0.0, 1.0);
        tint *= mix(1.0 - draw.nature.y, 1.0, rise * rise * (3.0 - 2.0 * rise));
    }
#endif
    gl_Position = draw.view_projection * world;
    // Die inverse Transponierte, damit Normalen auch bei ungleichmäßiger Streckung senkrecht auf der Fläche bleiben.
#ifdef SKIN_NORMALS_WEIGHTED
    // model = W * Summe w R (mit Translation). Erst W entfernen, dann die Haut direkt und W
    // invers-transponiert anwenden. Der zusätzliche Identitätsknoten trägt W, auch bei Anhängen/Nebenansicht.
    mat3 world_basis = mat3(transforms.model[int(in_entity) + int(shape.skin_world.x)]);
    mat3 world_inverse = inverse(world_basis);
    vec3 skin_normal = world_inverse * (mat3(model) * normal);
    out_normal = transpose(world_inverse) * skin_normal;
#else
    out_normal = transpose(inverse(mat3(model))) * normal;
#endif
#ifdef TANGENTS
    vec4 tangent = vertex_tangent(in_entity);
    out_tangent = vec4(mat3(model) * tangent.xyz, tangent.w * sign(determinant(mat3(model))));
#endif
    out_uv = in_uv;
#ifdef MATERIAL_UVS
    map_uvs(in_uv, out_map_uv[0], out_map_uv[1], out_map_uv[2]);
#endif
#ifdef UV_PROGRAMS
    vec4 program_layers, program_color;
    vec3 program_normal;
    program_inputs(program_layers, program_color, program_normal);
    out_program_layers = program_layers;
    out_program_color = program_color;
    out_program_normal = program_normal;
    program_model = mat3(model);
#ifdef SKINNED
    if ((int(shape.morph.x) & 128) != 0) {
        program_model = mat3(transforms.model[int(in_entity) + int(shape.skin_world.x)]);
        program_skin = inverse(program_model) * mat3(model);
    }
#endif
    out_program_object = position;
    out_program_vertex_color = vertex_color();
    run_vertex_programs(program_layers, program_color, program_normal, world.xyz, position, out_normal);
#endif
    out_light_uv = second_uv();
#ifdef SKINNED
    // Häute empfangen immer Schatten (ihre Gelenkmatrizen tragen kein Kennzeichen); den Lichtebenen-Wert trägt die
    // erste Gelenkmatrix des Exemplars ungemischt (engine_light_layers.f90), ohne Angabe 0.
    out_shadeless = transforms.model[in_entity][1][3];
    out_fade = 0.0;
#else
    out_shadeless = model[1][3];
    // In der letzten Zeile steht die Nummer des feineren Modells und dahinter sein Anteil (visible_kernel).
    float pair = model[2][3];
    float share = fract(pair);
    out_fade = pair <= 0.0 ? 0.0 : (abs(floor(pair) - draw.eye.w) < 0.5 ? share : -share);
#endif
    // Eckpunktfarben multiplizieren die Farbe des Materials, wie glTF es vorsieht. Liest ein Programm der
    // Materialregel vertex-color (Wort 9 Bit 26, „Vertexfarbe getrennt“), wirkt die Eckpunktfarbe nur über das Programm.
#ifdef UV_PROGRAMS
    out_base_color = vec4(draw.base_color.rgb * tint, draw.base_color.a)
                     * ((uv_draw.color.x & 0x4000000u) != 0u ? vec4(1.0) : vertex_color());
#else
    out_base_color = vec4(draw.base_color.rgb * tint, draw.base_color.a) * vertex_color();
#endif
    out_position = world.xyz;
}
