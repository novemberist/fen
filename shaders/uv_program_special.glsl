// Spezialisierte UV-Programme: derselbe Schritt wie im Interpreter (uv_program_step in
// uv_program.glsl), aber Operation, Ziel, Quellen und Angabe jeder Anweisung sind Spezialisierungskonstanten. Die
// Engine schreibt deren Vorgabewerte vor SDL_CreateGPUShader in die SPIR-V (src/render/spirv_patch.f90; SDL3 GPU
// reicht keine Spezialisierung durch), der Treiber setzt sie ein und faltet jede Fallunterscheidung weg: Übrig bleibt
// die Rechnung des Programms als gerade Folge, ohne Schleife, Laden der Anweisungen oder Registerwahl.
// Werte und Aufbau: src/render/uv_specialization.f90.
//
// Ein Strom von UV_SPECIAL_STEPS Schritten trägt alle verschiedenen Programme eines Teils hintereinander; hinter jedem
// steht ein Schritt UV_OP_EMIT (Quelle: Ergebnisregister, Angabe: Ausgang 0..3). Schritte mit Operation 0 (Vorgabe)
// entfallen. Die Register gehen von Programm zu Programm weiter: Der Prüfer lässt kein Programm ein Register lesen,
// das es nicht selbst zuvor ganz geschrieben hat. uv_special_map_m (Konstante 4 · UV_SPECIAL_STEPS + m) nennt je
// Karte m den Ausgang plus 1, 0 keiner.
//
// Farbprogramme: Das Farbprogramm des Teils steht als letztes im Strom; seine Ausgabeschritte tragen als Angabe
// 4 (albedo), 5 (emission) oder 6 (final) und schreiben uv_special_albedo, uv_special_emission, uv_special_final;
// dazu 9 (surface) und 10 (normal) in uv_special_surface, uv_special_normal und 11 (normal-world) ebenfalls in
// uv_special_normal (die beiden schließen sich aus).
// uv_special_color (Konstante 4 · UV_SPECIAL_STEPS + 6) nennt seine Ausgänge (Bit 0 albedo, 1 emission, 2 final,
// 5 surface, 6 normal, 7 normal-world: Bit Art − 2).
// Der Einbinder stellt void uv_special_emitted(uint which, vec2 uv) bereit: Jeder UV-Ausgang meldet sich dort, damit
// `map k` des Farbprogramms den Texel an der wirksamen UV der Karte liest (mesh.frag; im Prüfkern leer).
//
// Lichtprogramme (nur mit UV_LIGHT_PROGRAMS: die *_uvlit-Varianten von mesh.frag und der Prüfkern): ein dritter
// Strom von UV_LIGHT_STEPS = 24 Schritten (drei Zeilen zu acht, so lang wie das längste Lichtprogramm) ab SpecId
// UV_LIGHT_FIRST für das Lichtprogramm des Teils, ohne Ausgabeschritt; dahinter
// uv_special_light (Register des Ausgangs diffuse plus 1, 0 keins), uv_special_light_specular (Glanz der Engine) und
// uv_special_light_maps (Bit k: das Programm liest map k). mesh.frag ruft uv_special_light_run je direktem Licht mit
// light und shading_normal in den Eingaben; die Register beginnen je Licht leer.

// Mit UV_SPECIAL_VERTEX (mesh.vert und Prüfkern) der Strom der Eckpunktprogramme: vier Zeilen zu acht
// Schritten, Ausgänge sind volle Vierer (uv_program_result4), keine Karten; je verschiedenem Programm seine
// Anweisungen, dahinter je Eckpunktergebnis, das es liefert, ein Schritt UV_OP_EMIT.
//
// Zahl der Schritte: acht (Eckpunkt: vier) Zeilen zu je acht unten (UV_SPECIAL_EIGHT), mit UV_SPECIAL_LONG (nur die
// Familie *_uvspecproc, nie zusammen mit UV_LIGHT_PROGRAMS) sechzehn; muss
// zu UV_SPECIAL_STEPS, MAX_UV_PROC_STEPS beziehungsweise UV_VERTEX_SPECIAL_STEPS in src/render/uv_specialization.f90
// passen (das Patchen findet sonst eine Konstante nicht). Mit UV_VERTEX_WIDE (breiter Eckpunktstrom, nur für Teile, die
// ihn brauchen) sind es zwölf Zeilen, also 96 Schritte und 384 Konstanten; der schmale Strom bleibt bei vier Zeilen.
#if defined(UV_SPECIAL_SHORT) && (defined(UV_LIGHT_PROGRAMS) || defined(UV_SPECIAL_LONG) || defined(UV_SPECIAL_VERTEX))
#error "Widersprüchliche Belegung der Spezialisierung"
#endif
#ifdef UV_SPECIAL_VERTEX
#ifdef UV_VERTEX_WIDE
#define UV_SPECIAL_STEPS 96
#else
#define UV_SPECIAL_STEPS 32
#endif
#elif defined(UV_SPECIAL_SHORT)
#define UV_SPECIAL_STEPS 48
#elif defined(UV_SPECIAL_LONG)
#define UV_SPECIAL_STEPS 128
#else
#define UV_SPECIAL_STEPS 64
#endif
const uint UV_OP_EMIT = 32u;

// Register, Eingaben und Ausgänge des Stroms sind globale Variablen (Private, je Aufruf des Shaders eigen), der
// Schritt nimmt nur seine vier Spezialisierungskonstanten. Als Argumente kopierte glslang sie je Schritt über eine
// Variable hin und zurück (rund 1 KB SPIR-V je Schritt). Jeder
// Einstieg (uv_special_run, uv_special_vertex_run, uv_special_light_run) setzt die Globalen, die er liest, zu Beginn.
UvProgramInputs uv_special_inputs;
vec4 uv_special_r0, uv_special_r1, uv_special_r2, uv_special_r3, uv_special_r4, uv_special_r5, uv_special_r6,
     uv_special_r7;
uint uv_special_bad, uv_special_failed;
#ifdef UV_SPECIAL_VERTEX
vec4 uv_special_v0, uv_special_v1, uv_special_v2, uv_special_v3;
#else
vec2 uv_special_o0, uv_special_o1, uv_special_o2, uv_special_o3;
#endif

// Register und Fehlerbits leer (Anfang jedes Stroms, im Lichtstrom je Licht).
#define UV_SPECIAL_CLEAR_REGISTERS { \
    uv_special_r0 = vec4(0.0); uv_special_r1 = vec4(0.0); uv_special_r2 = vec4(0.0); uv_special_r3 = vec4(0.0); \
    uv_special_r4 = vec4(0.0); uv_special_r5 = vec4(0.0); uv_special_r6 = vec4(0.0); uv_special_r7 = vec4(0.0); \
    uv_special_bad = 0u; }
// Die Register als Argumentliste für uv_program_step und die Ergebnisfunktionen von uv_program.glsl.
#define UV_SPECIAL_REGISTERS uv_special_r0, uv_special_r1, uv_special_r2, uv_special_r3, uv_special_r4, \
    uv_special_r5, uv_special_r6, uv_special_r7, uv_special_bad

// Je Schritt k = 8 · m + j vier Konstanten ab 4 · k (Name mit m und j, weil der Präprozessor nicht rechnet).
#define UV_SPECIAL_STEP(m, j) \
    layout(constant_id = 4 * (8 * m + j)) const uint uv_special_op_##m##_##j = 0u; \
    layout(constant_id = 4 * (8 * m + j) + 1) const uint uv_special_to_##m##_##j = 0u; \
    layout(constant_id = 4 * (8 * m + j) + 2) const uint uv_special_from_##m##_##j = 0u; \
    layout(constant_id = 4 * (8 * m + j) + 3) const uint uv_special_given_##m##_##j = 0u;
#define UV_SPECIAL_EIGHT(m) UV_SPECIAL_STEP(m, 0) UV_SPECIAL_STEP(m, 1) UV_SPECIAL_STEP(m, 2) UV_SPECIAL_STEP(m, 3) \
    UV_SPECIAL_STEP(m, 4) UV_SPECIAL_STEP(m, 5) UV_SPECIAL_STEP(m, 6) UV_SPECIAL_STEP(m, 7)
UV_SPECIAL_EIGHT(0) UV_SPECIAL_EIGHT(1) UV_SPECIAL_EIGHT(2) UV_SPECIAL_EIGHT(3)
#ifdef UV_VERTEX_WIDE
// Die weiteren acht Zeilen des breiten Eckpunktstroms (Schritte 32..95).
UV_SPECIAL_EIGHT(4) UV_SPECIAL_EIGHT(5) UV_SPECIAL_EIGHT(6) UV_SPECIAL_EIGHT(7)
UV_SPECIAL_EIGHT(8) UV_SPECIAL_EIGHT(9) UV_SPECIAL_EIGHT(10) UV_SPECIAL_EIGHT(11)
#endif

#ifdef UV_SPECIAL_VERTEX
// Ein Schritt des Eckpunktstroms: Ausgang (voller Vierer) schreiben, eine Anweisung rechnen oder nichts.
void uv_special_vertex_step(uint op, uint to, uint from, uint given) {
    if (op == UV_OP_EMIT) {
        bool wrong;
        vec4 value = uv_program_result4(from, UV_SPECIAL_REGISTERS, wrong);
        switch (given) {
        case 0u: uv_special_v0 = value; break;
        case 1u: uv_special_v1 = value; break;
        case 2u: uv_special_v2 = value; break;
        default: uv_special_v3 = value; break;
        }
        if (wrong) uv_special_failed |= 1u << given;
    } else if (op != 0u) {
        uv_program_step(op, to, from, given, 0u, uv_special_inputs, UV_SPECIAL_REGISTERS);
    }
}

#define UV_SPECIAL_VERTEX_RUN(m, j) uv_special_vertex_step(uv_special_op_##m##_##j, uv_special_to_##m##_##j, \
    uv_special_from_##m##_##j, uv_special_given_##m##_##j);
#define UV_SPECIAL_VERTEX_EIGHT(m) UV_SPECIAL_VERTEX_RUN(m, 0) UV_SPECIAL_VERTEX_RUN(m, 1) \
    UV_SPECIAL_VERTEX_RUN(m, 2) UV_SPECIAL_VERTEX_RUN(m, 3) UV_SPECIAL_VERTEX_RUN(m, 4) UV_SPECIAL_VERTEX_RUN(m, 5) \
    UV_SPECIAL_VERTEX_RUN(m, 6) UV_SPECIAL_VERTEX_RUN(m, 7)

// Alle Eckpunktprogramme des Teils; failed: Bit k, wenn Ergebnis k das feste Fehlerergebnis (0, 0, 0, 0) trägt.
void uv_special_vertex_run(UvProgramInputs inputs, out vec4 o0, out vec4 o1, out vec4 o2, out vec4 o3,
                           out uint failed) {
    uv_special_inputs = inputs;
    UV_SPECIAL_CLEAR_REGISTERS
    uv_special_v0 = vec4(0.0); uv_special_v1 = vec4(0.0); uv_special_v2 = vec4(0.0); uv_special_v3 = vec4(0.0);
    uv_special_failed = 0u;
    UV_SPECIAL_VERTEX_EIGHT(0) UV_SPECIAL_VERTEX_EIGHT(1) UV_SPECIAL_VERTEX_EIGHT(2) UV_SPECIAL_VERTEX_EIGHT(3)
#ifdef UV_VERTEX_WIDE
    UV_SPECIAL_VERTEX_EIGHT(4) UV_SPECIAL_VERTEX_EIGHT(5) UV_SPECIAL_VERTEX_EIGHT(6) UV_SPECIAL_VERTEX_EIGHT(7)
    UV_SPECIAL_VERTEX_EIGHT(8) UV_SPECIAL_VERTEX_EIGHT(9) UV_SPECIAL_VERTEX_EIGHT(10) UV_SPECIAL_VERTEX_EIGHT(11)
#endif
    o0 = uv_special_v0; o1 = uv_special_v1; o2 = uv_special_v2; o3 = uv_special_v3;
    failed = uv_special_failed;
}
#else
UV_SPECIAL_EIGHT(4) UV_SPECIAL_EIGHT(5)
#ifndef UV_SPECIAL_SHORT
UV_SPECIAL_EIGHT(6) UV_SPECIAL_EIGHT(7)
#endif
#ifdef UV_SPECIAL_LONG
// Die weiteren acht Zeilen der Familie *_uvspecproc (Schritte 64..127).
UV_SPECIAL_EIGHT(8) UV_SPECIAL_EIGHT(9) UV_SPECIAL_EIGHT(10) UV_SPECIAL_EIGHT(11)
UV_SPECIAL_EIGHT(12) UV_SPECIAL_EIGHT(13) UV_SPECIAL_EIGHT(14) UV_SPECIAL_EIGHT(15)
#endif
layout(constant_id = 4 * UV_SPECIAL_STEPS + 0) const uint uv_special_map_0 = 0u;
layout(constant_id = 4 * UV_SPECIAL_STEPS + 1) const uint uv_special_map_1 = 0u;
layout(constant_id = 4 * UV_SPECIAL_STEPS + 2) const uint uv_special_map_2 = 0u;
layout(constant_id = 4 * UV_SPECIAL_STEPS + 3) const uint uv_special_map_3 = 0u;
layout(constant_id = 4 * UV_SPECIAL_STEPS + 4) const uint uv_special_map_4 = 0u;
layout(constant_id = 4 * UV_SPECIAL_STEPS + 5) const uint uv_special_map_5 = 0u;

layout(constant_id = 4 * UV_SPECIAL_STEPS + 6) const uint uv_special_color = 0u;

#ifdef UV_LIGHT_PROGRAMS
#ifdef UV_SPECIAL_LONG
#error "UV_LIGHT_PROGRAMS und UV_SPECIAL_LONG schließen sich aus"
#endif
#define UV_LIGHT_STEPS 24
#define UV_LIGHT_FIRST (4 * UV_SPECIAL_STEPS + 7)
#define UV_LIGHT_STEP(m, j) \
    layout(constant_id = UV_LIGHT_FIRST + 4 * (8 * m + j)) const uint uv_light_op_##m##_##j = 0u; \
    layout(constant_id = UV_LIGHT_FIRST + 4 * (8 * m + j) + 1) const uint uv_light_to_##m##_##j = 0u; \
    layout(constant_id = UV_LIGHT_FIRST + 4 * (8 * m + j) + 2) const uint uv_light_from_##m##_##j = 0u; \
    layout(constant_id = UV_LIGHT_FIRST + 4 * (8 * m + j) + 3) const uint uv_light_given_##m##_##j = 0u;
#define UV_LIGHT_EIGHT(m) UV_LIGHT_STEP(m, 0) UV_LIGHT_STEP(m, 1) UV_LIGHT_STEP(m, 2) UV_LIGHT_STEP(m, 3) \
    UV_LIGHT_STEP(m, 4) UV_LIGHT_STEP(m, 5) UV_LIGHT_STEP(m, 6) UV_LIGHT_STEP(m, 7)
UV_LIGHT_EIGHT(0) UV_LIGHT_EIGHT(1) UV_LIGHT_EIGHT(2)
layout(constant_id = UV_LIGHT_FIRST + 4 * UV_LIGHT_STEPS) const uint uv_special_light = 0u;
layout(constant_id = UV_LIGHT_FIRST + 4 * UV_LIGHT_STEPS + 1) const uint uv_special_light_specular = 0u;
layout(constant_id = UV_LIGHT_FIRST + 4 * UV_LIGHT_STEPS + 2) const uint uv_special_light_maps = 0u;
#endif

// Ausgänge des Farbprogramms, je mit seinem festen Fehlerergebnis.
vec4 uv_special_albedo = vec4(0.0, 0.0, 0.0, 1.0);
vec4 uv_special_emission = vec4(0.0);
vec4 uv_special_final = vec4(0.0);
vec4 uv_special_surface = vec4(0.0);
vec4 uv_special_normal = vec4(0.0);

void uv_special_emitted(uint which, vec2 uv);

// Ein Schritt des Stroms: Ausgang schreiben, eine Anweisung rechnen oder nichts.
void uv_special_step(uint op, uint to, uint from, uint given) {
    if (op == UV_OP_EMIT && given >= 4u) {
        // Ausgang des Farbprogramms: Art given − 2 (albedo, emission, final, surface, normal, normal-world).
        bool wrong;
        vec4 value = uv_program_output(from, given - 2u, UV_SPECIAL_REGISTERS, wrong);
        if (given == 4u) uv_special_albedo = value;
        else if (given == 5u) uv_special_emission = value;
        else if (given == 6u) uv_special_final = value;
        else if (given == 9u) uv_special_surface = value;
        else uv_special_normal = value;
        if (wrong) uv_special_failed |= 1u << given;
    } else if (op == UV_OP_EMIT) {
        bool wrong;
        vec2 uv = uv_program_result(from, UV_SPECIAL_REGISTERS, wrong);
        switch (given) {
        case 0u: uv_special_o0 = uv; break;
        case 1u: uv_special_o1 = uv; break;
        case 2u: uv_special_o2 = uv; break;
        default: uv_special_o3 = uv; break;
        }
        if (wrong) uv_special_failed |= 1u << given;
        uv_special_emitted(given, uv);
    } else if (op != 0u) {
#ifdef UV_SPECIAL_SHORT
        uv_program_step_ordinary(op, to, from, given, 0u, uv_special_inputs, UV_SPECIAL_REGISTERS);
#else
        uv_program_step(op, to, from, given, 0u, uv_special_inputs, UV_SPECIAL_REGISTERS);
#endif
    }
}

#ifdef UV_SPECIAL_SHORT
void uv_special_heavy(uint op, uint to, uint from, uint given) {
    uv_program_step_procedural(op, to, from, given, 0u, uv_special_inputs, UV_SPECIAL_REGISTERS);
}
#define UV_SPECIAL_HEAVY(m, j) uv_special_heavy(uv_special_op_##m##_##j, uv_special_to_##m##_##j, \
    uv_special_from_##m##_##j, uv_special_given_##m##_##j);
#endif
#define UV_SPECIAL_RUN(m, j) uv_special_step(uv_special_op_##m##_##j, uv_special_to_##m##_##j, \
    uv_special_from_##m##_##j, uv_special_given_##m##_##j);
#define UV_SPECIAL_RUN_EIGHT(m) UV_SPECIAL_RUN(m, 0) UV_SPECIAL_RUN(m, 1) UV_SPECIAL_RUN(m, 2) UV_SPECIAL_RUN(m, 3) \
    UV_SPECIAL_RUN(m, 4) UV_SPECIAL_RUN(m, 5) UV_SPECIAL_RUN(m, 6) UV_SPECIAL_RUN(m, 7)

// Alle Programme des Teils; failed: Bit k, wenn Ausgang k das feste Fehlerergebnis (0, 0) trägt, Bit 4..6 für albedo,
// emission und final des Farbprogramms, 9 und 10 für surface und normal.
void uv_special_run(UvProgramInputs inputs, out vec2 o0, out vec2 o1, out vec2 o2, out vec2 o3, out uint failed) {
    uv_special_inputs = inputs;
    UV_SPECIAL_CLEAR_REGISTERS
    uv_special_o0 = vec2(0.0); uv_special_o1 = vec2(0.0); uv_special_o2 = vec2(0.0); uv_special_o3 = vec2(0.0);
    uv_special_failed = 0u;
#ifdef UV_SPECIAL_SHORT
    // Achtmal vier gewöhnliche und ein prozeduraler Platz, danach acht gewöhnliche.
    UV_SPECIAL_RUN(0, 0) UV_SPECIAL_RUN(0, 1) UV_SPECIAL_RUN(0, 2) UV_SPECIAL_RUN(0, 3) UV_SPECIAL_HEAVY(0, 4)
    UV_SPECIAL_RUN(0, 5) UV_SPECIAL_RUN(0, 6) UV_SPECIAL_RUN(0, 7) UV_SPECIAL_RUN(1, 0) UV_SPECIAL_HEAVY(1, 1)
    UV_SPECIAL_RUN(1, 2) UV_SPECIAL_RUN(1, 3) UV_SPECIAL_RUN(1, 4) UV_SPECIAL_RUN(1, 5) UV_SPECIAL_HEAVY(1, 6)
    UV_SPECIAL_RUN(1, 7) UV_SPECIAL_RUN(2, 0) UV_SPECIAL_RUN(2, 1) UV_SPECIAL_RUN(2, 2) UV_SPECIAL_HEAVY(2, 3)
    UV_SPECIAL_RUN(2, 4) UV_SPECIAL_RUN(2, 5) UV_SPECIAL_RUN(2, 6) UV_SPECIAL_RUN(2, 7) UV_SPECIAL_HEAVY(3, 0)
    UV_SPECIAL_RUN(3, 1) UV_SPECIAL_RUN(3, 2) UV_SPECIAL_RUN(3, 3) UV_SPECIAL_RUN(3, 4) UV_SPECIAL_HEAVY(3, 5)
    UV_SPECIAL_RUN(3, 6) UV_SPECIAL_RUN(3, 7) UV_SPECIAL_RUN(4, 0) UV_SPECIAL_RUN(4, 1) UV_SPECIAL_HEAVY(4, 2)
    UV_SPECIAL_RUN(4, 3) UV_SPECIAL_RUN(4, 4) UV_SPECIAL_RUN(4, 5) UV_SPECIAL_RUN(4, 6) UV_SPECIAL_HEAVY(4, 7)
    UV_SPECIAL_RUN_EIGHT(5)
#else
    UV_SPECIAL_RUN_EIGHT(0) UV_SPECIAL_RUN_EIGHT(1) UV_SPECIAL_RUN_EIGHT(2) UV_SPECIAL_RUN_EIGHT(3)
    UV_SPECIAL_RUN_EIGHT(4) UV_SPECIAL_RUN_EIGHT(5) UV_SPECIAL_RUN_EIGHT(6) UV_SPECIAL_RUN_EIGHT(7)
#ifdef UV_SPECIAL_LONG
    UV_SPECIAL_RUN_EIGHT(8) UV_SPECIAL_RUN_EIGHT(9) UV_SPECIAL_RUN_EIGHT(10) UV_SPECIAL_RUN_EIGHT(11)
    UV_SPECIAL_RUN_EIGHT(12) UV_SPECIAL_RUN_EIGHT(13) UV_SPECIAL_RUN_EIGHT(14) UV_SPECIAL_RUN_EIGHT(15)
#endif
#endif
    o0 = uv_special_o0; o1 = uv_special_o1; o2 = uv_special_o2; o3 = uv_special_o3;
    failed = uv_special_failed;
}

#ifdef UV_LIGHT_PROGRAMS
// Das Lichtprogramm des Teils für ein Licht (inputs.light, inputs.shading_normal gesetzt): sein Ausgang diffuse
// (xyz) oder das feste Fehlerergebnis (0, 0, 0) mit failed. Nur mit uv_special_light ungleich 0 zu rufen. Eingaben und
// Register setzt es je Licht neu (die Globalen hielten sonst den Stand des Fragmentstroms oder des Lichts davor).
void uv_light_step(uint op, uint to, uint from, uint given) {
    if (op != 0u) uv_program_step(op, to, from, given, 0u, uv_special_inputs, UV_SPECIAL_REGISTERS);
}
#define UV_LIGHT_RUN(m, j) uv_light_step(uv_light_op_##m##_##j, uv_light_to_##m##_##j, uv_light_from_##m##_##j, \
    uv_light_given_##m##_##j);
#define UV_LIGHT_RUN_EIGHT(m) UV_LIGHT_RUN(m, 0) UV_LIGHT_RUN(m, 1) UV_LIGHT_RUN(m, 2) UV_LIGHT_RUN(m, 3) \
    UV_LIGHT_RUN(m, 4) UV_LIGHT_RUN(m, 5) UV_LIGHT_RUN(m, 6) UV_LIGHT_RUN(m, 7)

vec3 uv_special_light_run(UvProgramInputs inputs, out bool failed) {
    uv_special_inputs = inputs;
    UV_SPECIAL_CLEAR_REGISTERS
    UV_LIGHT_RUN_EIGHT(0) UV_LIGHT_RUN_EIGHT(1) UV_LIGHT_RUN_EIGHT(2)
    return uv_program_output(uv_special_light - 1u, UV_OUT_EMISSION, UV_SPECIAL_REGISTERS, failed).xyz;
}
#endif

// Koordinate einer Karte: ihr Ausgang (which 1..4) oder unverändert keep (which 0).
vec2 uv_special_pick(uint which, vec2 keep, vec2 o0, vec2 o1, vec2 o2, vec2 o3) {
    switch (which) {
    case 0u: return keep;
    case 1u: return o0;
    case 2u: return o1;
    case 3u: return o2;
    default: return o3;
    }
}
#endif
