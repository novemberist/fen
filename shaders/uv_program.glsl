// Interpreter der UV-Programme je Materialkarte. Eingebunden von mesh.frag, für Eckpunktprogramme von mesh.vert
// (Variante UV_PROGRAMS) und vom Prüfkern uv_program_probe.comp; die Rechnung ist die von evaluate_uv32 in
// src/assets/uv_programs.f90 (dort auch Kodierung und Fehlermodell).
//
// Wer einbindet, stellt vorher bereit:
//   uvec4 uv_program_word(uint index)  ein Vierer des Speicher-Buffers UvPrograms (uv_program_pool%gpu_words):
//                                      Köpfe der Plätze 1..256 ab 0, dahinter Anweisungen und Konstanten
//   float uv_program_clock(uint clock) Wert der Materialuhr clock (0..15) in diesem Bild
//   vec4 uv_program_sample(uint map, vec2 at)  Abhängigkeitskarte map (nur 0) an at, RGBA, wie der Sampler des
//                                      Teils sie liest (mesh.frag: DEPENDENT_MAP; mesh.vert: nie gerufen)
//   vec4 uv_program_map_texel(uint map) Texel der Teilkarte map (0..5) an ihrer wirksamen UV, wie die Engine ihn liest
//                                      (`map`; mesh.vert und Prüfkerne ohne Teilkarten: fest)
//   vec4 uv_program_param(uint k)      Materialparameter k (0..3) des Auftrags (`param`): aus dem Uniform-Block
//                                      statt aus den Eingaben, damit die Parameter keine Register belegen
//   vec4 uv_program_dyn(uint k)        `dyn`: zusätzlicher Materialvierer k (0..2) des Auftrags aus dem
//                                      Uniform-Block, je Entity und Teil gesetzt (Vorgabe null)
//   vec4 uv_program_cube(uint slot, vec3 d)  RGBA des Würfels (Programmkarte slot 3 oder 4) in Richtung d
//                                      (endlich, nicht null), wie sein Sampler ihn liest (mesh.frag; mesh.vert: nie gerufen)
//   vec4 uv_program_cube_bias(uint slot, vec3 d, float bias)  dasselbe mit b.x als Mip-Bias zusätzlich zur
//                                      impliziten Ableitung (nur im Fragment; Stufe Licht ohne Ableitungen Stufe 0)
//   vec4 uv_program_attribute(uint k)  `attribute`: rohes Attribut _MP_k des Eckpunkts (mesh.vert aus dem
//                                      Extras-Buffer; im Fragment weist die Materialregel es ab: fest)
//   mat3 uv_program_model()            `model`: lineare Modellmatrix des Eckpunkts (mesh.vert; sonst fest)
//   vec4 uv_program_scene_depth(vec2 at)  `scene-depth`: Tiefenwert der Tiefenkopie an der Bildschirm-UV at in r.x
//                                      (nur die SCENE_DEPTH-Varianten; sonst nie gerufen, scene_depth_bad ist dann true)
//   float uv_program_scene_distance()  `scene-distance`: lineare Tiefe der Tiefenkopie am eigenen Bildpunkt minus
//                                      die eigene (nur SCENE_DEPTH; sonst nie gerufen)
// Spezialisiert (Define UV_SPECIALIZED) statt uv_program_clock:
//   float uv_program_value(uint at)    Wert der Uhr an Stelle at der Uhrwerte des Auftrags
//   uint uv_program_slot(uint selector)  Platz (1..256) des Programms nach der Auswahl seiner Konstanten: 1..6
//                                      Karte 0..5, 7 Farbprogramm, 8 Lichtprogramm, 9..12 Eckpunktergebnis 1..4 (das
//                                      Wort des Teils wie in UvDraw), immer & 0xffffu (darüber Nebel, Arten, Glanz,
//                                      Ausgang)
// Dann übernimmt uv_program_special.glsl (nach dieser Datei eingebunden) den Ablauf; der Interpreter entfällt.
//
// Alle Zwischenwerte sind precise (SPIR-V NoContraction): kein FMA, kein Umordnen, Skalarprodukte und
// Längenquadrate links nach rechts. Fehler reisen als Bits je Komponente (Teilen durch null, Normieren der
// Nullrichtung), nie über NaN oder Unendlich: Vulkan sichert beides nicht zu. Trägt das Ergebnis x oder y ein Bit
// oder ist es nicht endlich (an den Bits geprüft), liefert das Programm das feste Fehlerergebnis (0, 0); ein
// Eckpunktprogramm prüft alle vier Komponenten und liefert sonst (0, 0, 0, 0).

struct UvProgramInputs {
    vec2 uv[3];       // UV-Lagen 0..2 roh (ohne Wahl der Lage, ohne uv_scroll)
    vec4 color;       // wirksame Farbe (_UV_COLOR), unbegrenzt
    vec3 normal;      // wirksame Normale (_UV_NORMAL), nicht normiert
    vec3 view;        // Weltort minus Kamera
    vec4 vertex[4];   // interpolierte Ergebnisse der Eckpunktprogramme des Teils, volle Vierer
    uint vertex_bad;  // Bit k: Ergebnis k scheiterte an einem Eckpunkt (immer 0: ein gescheitertes Ergebnis ist eine feste Null)
    mat3 basis;       // Spalten T, B, N (uv_program_frame)
    bool basis_bad;   // die Basis des Bildpunkts ist ungültig (Nullrichtung, fehlende Tangente): basis scheitert
    vec4 base_color;  // interpolierte Grundfarbe (Faktor mal Eckpunktfarbe), `base_color`
    // Homogene Bildschirmlage des Bildpunkts (Projektion mal Weltort mit w = 1), die Größen der Projektion
    // (near, far, aspect, 0) und ob es die Tiefenkopie gibt. Nur die Varianten mit SCENE_DEPTH setzen scene_depth_bad
    // auf false; sonst scheitern scene-depth und scene-distance (die Materialregel lässt sie nur mit :scene-depth zu).
    // clip und projection gibt es im Fragment jeder Programmvariante.
    vec4 clip;
    vec4 projection;
    bool scene_depth_bad;
    // Ort im Raum des Modells (nach Morphs, vor Haut und Matrix), Ort in der Welt und Normale
    // in der Welt (interpoliert, nicht normiert); im Eckpunkt die des Eckpunkts (object, world, world-normal).
    vec3 object;
    vec3 world;
    vec3 world_normal;
    // Rohe Eckpunktfarbe COLOR_0 (ohne (1, 1, 1, 1)), im Fragment interpoliert; Bildschirm-UV des Bildpunkts
    // (gl_FragCoord durch die Bildgröße, v nach unten; nur im Fragment, im Eckpunkt null).
    vec4 vertex_color;
    vec2 screen_uv;
#if defined(UV_LIGHT_PROGRAMS) || defined(UV_PROGRAM_FULL)
    vec3 shading_normal; // nur Stufe Licht: Normale der Engine (normiert, nach Normalenkarte), `shading_normal`
    vec3 light;       // nur Stufe Licht: Richtung zum jeweiligen Licht (Länge 1), `light`
#endif
};

const uint UV_OP_UV = 1u, UV_OP_CONST = 2u, UV_OP_COLOR = 3u, UV_OP_NORMAL = 4u, UV_OP_TIME = 5u, UV_OP_VERTEX = 6u,
           UV_OP_ADD = 7u, UV_OP_SUB = 8u, UV_OP_MUL = 9u, UV_OP_DIV = 10u, UV_OP_FRAC = 11u, UV_OP_FLOOR = 12u,
           UV_OP_ABS = 13u, UV_OP_SIN = 14u, UV_OP_COS = 15u, UV_OP_SWIZZLE = 16u, UV_OP_COMBINE = 17u,
           UV_OP_SAMPLE = 18u, UV_OP_VIEW = 19u, UV_OP_BASIS = 20u, UV_OP_NORMALIZE = 21u, UV_OP_DOT3 = 22u,
           UV_OP_CROSS = 24u;
// Materialprogramme: die Operationen, die Farbprogramme im Bild brauchen, dazu cube, attribute und model (29, 36, 37)
// und shading_normal und light (34, 35) der Stufe Licht. Die Stufe Licht
// gibt es nur in den spezialisierten *_uvlit-Varianten (UV_LIGHT_PROGRAMS) und im Prüfkern (UV_PROGRAM_FULL); sonst sind
// 34 und 35 unbekannt (Fehler in allen Komponenten), dort erreicht sie keine Regel.
const uint UV_OP_DOT4 = 23u, UV_OP_MIN = 25u, UV_OP_MAX = 26u, UV_OP_SATURATE = 27u, UV_OP_TO_LINEAR = 28u,
           UV_OP_CUBE = 29u, UV_OP_MAP = 30u, UV_OP_PARAM = 31u, UV_OP_BASE_COLOR = 33u, UV_OP_ATTRIBUTE = 36u,
           UV_OP_MODEL = 37u, UV_OP_SELECT = 38u, UV_OP_SKIN_DIRECTION = 39u;
// Zusätzlicher Materialvierer k (0..2) je Entity und Materialteil (dyn k), in allen Stufen.
const uint UV_OP_DYN = 41u;
// Gegenrichtung zu basis, eine Richtung aus dem Tangentenraum in die Welt
// (r = a.x·T + a.y·B + a.z·N der Spalten T, B, N), w = 0, ohne Normieren; in Fragment- und Lichtprogrammen.
const uint UV_OP_FROM_BASIS = 42u;
// Würfelabtastung mit Mip-Bias b.x zusätzlich zur impliziten Ableitung (kein absoluter LOD);
// im Eckpunkt nicht zulässig, in der Stufe Licht ohne Ableitungen Stufe 0.
const uint UV_OP_CUBE_BIAS = 43u;
// Szenentiefe an einer Bildschirm-UV (roh in r.x), homogene Bildschirmlage des Bildpunkts und
// die Größen der Projektion; nur im Fragment, nur in den SCENE_DEPTH-Varianten (Materialregel :scene-depth).
const uint UV_OP_SCENE_DEPTH = 44u, UV_OP_CLIP = 45u, UV_OP_PROJECTION = 46u;
// Ort im Modell, Ort und Normale in der Welt, je (x, y, z, 0), in allen Stufen.
const uint UV_OP_OBJECT = 47u, UV_OP_WORLD = 48u, UV_OP_WORLD_NORMAL = 49u;
// pow, sqrt, exp, log, atan2 (komponentenweise, alle Stufen), rohe Eckpunktfarbe, Bildschirm-UV und Abstand der
// Szene hinter dem Bildpunkt (die beiden letzten nur im Fragment).
const uint UV_OP_POW = 50u, UV_OP_SQRT = 51u, UV_OP_EXP = 52u, UV_OP_LOG = 53u, UV_OP_ATAN2 = 54u,
           UV_OP_VERTEX_COLOR = 55u, UV_OP_SCREEN_UV = 56u, UV_OP_SCENE_DISTANCE = 57u;
// Farbrampe live (nur Fragment, nur Materialregel), gerechnet in uv_procedural.glsl; nur mit UV_PROCEDURAL und
// in der Stufe 2 bekannt, sonst Fehler in allen Komponenten.
#ifdef UV_PROCEDURAL
const uint UV_OP_RAMP = 59u;
// Rauschen live (Wert, Perlin und Worley), ebenso nur mit UV_PROCEDURAL und in der Stufe 2.
const uint UV_OP_NOISE = 58u;
// Muster live (brick, tile, hex, checker, stripes, dots, radial; uv_pattern.glsl), ebenso.
const uint UV_OP_PATTERN = 60u;
// Richtung aus dem Tangentenraum einer Koordinate in die Welt (uv-frame, drei Quellen), ebenso.
const uint UV_OP_UV_FRAME = 61u;
#endif
#if defined(UV_LIGHT_PROGRAMS) || defined(UV_PROGRAM_FULL)
const uint UV_OP_SHADING_NORMAL = 34u, UV_OP_LIGHT = 35u;
#endif
// Stufe des Interpreters: 0 kennt nur die Schritte der UV-Programme, 1 dazu die der Materialprogramme und das
// Farbprogramm. Diese verdoppeln den Code des Interpreters und seine Spills; deshalb hängen sie an einer
// Spezialisierungskonstante (SpecId 0 der *_uvprog-Shader), die der Renderer nur für Teile setzt, deren Programme sie
// brauchen (Wort 9, Bit 21). Ohne Patch bleibt der Interpreter in Stufe 0. Spezialisiert faltet der Treiber ungenutzte
// Schritte ohnehin; der Prüfkern der Materialprogramme setzt UV_PROGRAM_FULL.
// Stufe 2 kennt dazu die Rampe (UV_PROCEDURAL, uv_procedural.glsl): spezialisiert nur die Familie *_uvspecproc
// und der Prüfkern als Konstante, im Interpreter (*_uvprog) über SpecId 0 = 2 für Teile mit Wort 9, Bit 27.
#if defined(UV_PROCEDURAL) && (defined(UV_SPECIALIZED) || defined(UV_PROGRAM_FULL))
const uint uv_program_level = 2u;
#elif defined(UV_SPECIALIZED) || defined(UV_PROGRAM_FULL)
const uint uv_program_level = 1u;
#else
layout(constant_id = 0) const uint uv_program_level = 0u;
#endif

// Arten der Ausgänge (uv_programs.f90, UV_OUT_*); im Kopf eines Materialprogramms je Ausgang ein Byte Art · 8 + Register.
const uint UV_OUT_UV = 1u, UV_OUT_ALBEDO = 2u, UV_OUT_EMISSION = 3u, UV_OUT_FINAL = 4u, UV_OUT_VERTEX = 6u;
// surface (Rauheit, Metall, Deckkraft, in w die Maske der gesetzten Anteile) und normal
// (Normale im Tangentenraum, xyz); normal-world (Normale in der Welt, xyz; schließt normal aus).
const uint UV_OUT_SURFACE = 7u, UV_OUT_NORMAL = 8u, UV_OUT_NORMAL_WORLD = 9u;
#if defined(UV_LIGHT_PROGRAMS) || defined(UV_PROGRAM_FULL)
// diffuse erreicht xyz und scheitert zu (0, 0, 0): Es nimmt uv_program_output mit der Art emission.
const uint UV_OUT_DIFFUSE = 5u;
#endif

// Nicht endlich: alle Bits des Exponenten gesetzt (ganzzahlig geprüft, kein Vertrauen auf isnan/isinf).
bool uv_program_infinite(float x) {
    return (floatBitsToUint(x) & 0x7f800000u) == 0x7f800000u;
}

// NaN an den Bits: min, max und saturate wählen wie das Orakel (min = b < a ? b : a, ein NaN im ersten
// Operanden bleibt). Die Prüfung steht ausdrücklich in der Bedingung, damit der Übersetzer die Auswahl nicht zu einem
// fmin/fmax/fsat der Hardware macht, das NaN anders behandelt.
bool uv_program_nan(float x) {
    return (floatBitsToUint(x) & 0x7fffffffu) > 0x7f800000u;
}

// Nicht normal (Flush to zero): Exponentenbits null, also ±0 und Subnormale, werden zu +0.
float uv_program_normal(float x) {
    return (floatBitsToUint(x) & 0x7f800000u) == 0u ? 0.0 : x;
}

// pow, sqrt, exp, log und atan2 einer Komponente (Vertrag wie math_kernel in src/assets/uv_programs.f90).
// Eingaben und Ergebnis mit Flush to zero; der Bereich wird an den Eingängen geprüft (Vulkan sichert weder NaN noch ∞
// zu), nie am Ergebnis: pow scheitert an a < 0, a = 0 mit b ≤ 0 und z = b·log2 a über 126 (unter −126 ist es 0;
// pow(0, b > 0) = 0), sqrt an a < 0, exp an a über 88 (unter −88 ist es 0), log an a ≤ 0, atan2 an a = b = 0, alle an
// nicht endlichen Eingängen. wild: gescheitert, der Wert ist dann 0. pow ist exp2(b·log2 a) mit dem geprüften z.
float uv_program_math(uint op, float a, float b, out bool wild) {
    float x = uv_program_normal(a);
    float y = uv_program_normal(b);
    precise float z = 0.0;
    float r = 0.0;
    wild = uv_program_infinite(a) || ((op == UV_OP_POW || op == UV_OP_ATAN2) && uv_program_infinite(b));
    if (op == UV_OP_POW) {
        wild = wild || x < 0.0 || (x == 0.0 && y <= 0.0);
        if (!wild && x > 0.0) {
            z = log2(x);
            z = z * y;
            wild = !(z <= 126.0);
            r = z < -126.0 ? 0.0 : exp2(z);
        }
    } else if (op == UV_OP_SQRT) {
        wild = wild || x < 0.0;
        r = sqrt(wild ? 0.0 : x);
    } else if (op == UV_OP_EXP) {
        wild = wild || x > 88.0;
        r = (wild || x < -88.0) ? 0.0 : exp(x);
    } else if (op == UV_OP_LOG) {
        wild = wild || !(x > 0.0);
        r = log(wild ? 1.0 : x);
    } else {
        wild = wild || (x == 0.0 && y == 0.0);
        r = atan(wild ? 0.0 : x, wild ? 1.0 : y);
    }
    return wild ? 0.0 : uv_program_normal(r);
}

// sRGB nach linear (IEC 61966-2-1) für c ≥ 0 (to_linear); die Spiegelung für negative Werte im Schritt.
float uv_program_srgb(float c) {
    precise float x;
    if (c <= 0.04045) {
        x = c / 12.92;
    } else {
        x = c + 0.055;
        x = x / 1.055;
        x = pow(x, 2.4);
    }
    return x;
}

// Register des Ausgangs which (0..3) aus dem vierten Wort des Kopfs: Unter 8 ist es das eine Ergebnisregister eines
// UV-Programms, sonst das Ausgangswort eines Materialprogramms (je Ausgang ein Byte).
uint uv_program_register(uint head, uint which) {
    return head < 8u ? head : (head >> (8u * which)) & 7u;
}

// Register: acht einzelne Variablen statt eines Feldes. Ein Feld mit Index zur Laufzeit legt der Übersetzer in den
// Speicher (Scratch); die Nummer ist je Auftrag gleich, eine Fallunterscheidung bleibt deshalb in den Registern.
vec4 uv_program_get(uint i, vec4 r0, vec4 r1, vec4 r2, vec4 r3, vec4 r4, vec4 r5, vec4 r6, vec4 r7) {
    switch (i & 7u) {
    case 0u: return r0;
    case 1u: return r1;
    case 2u: return r2;
    case 3u: return r3;
    case 4u: return r4;
    case 5u: return r5;
    case 6u: return r6;
    default: return r7;
    }
}

void uv_program_set(uint i, vec4 t, inout vec4 r0, inout vec4 r1, inout vec4 r2, inout vec4 r3, inout vec4 r4,
                    inout vec4 r5, inout vec4 r6, inout vec4 r7) {
    switch (i & 7u) {
    case 0u: r0 = t; break;
    case 1u: r1 = t; break;
    case 2u: r2 = t; break;
    case 3u: r3 = t; break;
    case 4u: r4 = t; break;
    case 5u: r5 = t; break;
    case 6u: r6 = t; break;
    default: r7 = t; break;
    }
}

// Werte einer Konstanten und einer Uhr. Im Interpreter liegt der erste Konstantenvierer des Programms im Kopf
// (first), die Uhr wird über die Maske des Auftrags gefunden. Spezialisiert (uv_program_special.glsl) trägt p
// einer Konstanten die Auswahl (p / 256: welches Wort des Auftrags den Platz nennt, uv_program_slot) und den
// Vierer darin (p % 256), p einer Uhr schon ihre Stelle in den Werten des Auftrags; der Einbinder stellt dort
// uv_program_value(at) und uv_program_slot(selector) bereit. So nennt die Pipeline keinen Platz und keine Zahl:
// Programme gleicher Struktur teilen sie.
#ifdef UV_SPECIALIZED
vec4 uv_program_constant(uint first, uint p) {
    return uintBitsToFloat(uv_program_word(uv_program_word(uv_program_slot(p >> 8u) - 1u).z + (p & 255u)));
}

float uv_program_time(uint p) {
    return uv_program_value(p);
}
#else
vec4 uv_program_constant(uint first, uint p) {
    return uintBitsToFloat(uv_program_word(first + p));
}

float uv_program_time(uint p) {
    return uv_program_clock(p);
}
#endif

#ifdef UV_PROCEDURAL
#include "uv_procedural.glsl"
#endif

// Die Schritte der Materialprogramme, im Interpreter nur in der Stufe 1 (aus uv_program_step gerufen, Quellen a,
// b und ihre Bits schon gelesen); Unbekanntes setzt die Fehlerbits aller Komponenten.
void uv_program_step_more(uint op, uint s, uint p, UvProgramInputs inputs, vec4 a, vec4 b, uint ba, uint bb, vec4 r0,
                          vec4 r1, vec4 r2, vec4 r3, vec4 r4, vec4 r5, vec4 r6, vec4 r7, uint bad, inout vec4 t,
                          inout uint tb) {
    precise float sum, part;
    switch (op) {
    case UV_OP_DOT4:
        // (((x·a + y·b) + z·c) + w·d), jeder Schritt einzeln gerundet, vierfach; Bits aus allen acht Komponenten.
        sum = a.x * b.x;
        part = a.y * b.y;
        sum = sum + part;
        part = a.z * b.z;
        sum = sum + part;
        part = a.w * b.w;
        sum = sum + part;
        t = vec4(sum);
        tb = (ba | bb) != 0u ? 15u : 0u;
        break;
    case UV_OP_MIN:
        for (uint k = 0u; k < 4u; k++) t[k] = !uv_program_nan(a[k]) && b[k] < a[k] ? b[k] : a[k];
        tb = ba | bb;
        break;
    case UV_OP_MAX:
        for (uint k = 0u; k < 4u; k++) t[k] = !uv_program_nan(a[k]) && a[k] < b[k] ? b[k] : a[k];
        tb = ba | bb;
        break;
    case UV_OP_SATURATE:
        // min(max(x, 0), 1): −0 bleibt, NaN reicht durch.
        for (uint k = 0u; k < 4u; k++) t[k] = uv_program_nan(a[k]) ? a[k] : (a[k] < 0.0 ? 0.0 : (1.0 < a[k] ? 1.0 : a[k]));
        tb = ba;
        break;
    case UV_OP_TO_LINEAR:
        for (uint k = 0u; k < 3u; k++) t[k] = a[k] < 0.0 ? -uv_program_srgb(-a[k]) : uv_program_srgb(a[k]);
        t.w = a.w;
        tb = ba;
        break;
    case UV_OP_CUBE: {
        // Würfel slot p (3 oder 4) in Richtung a.xyz; Längenquadrat links nach rechts. Wie sample läuft die
        // Abtastung in jedem Bildpunkt (einheitlicher Ablauf für die Ableitungen), an einer nicht endlichen oder der
        // Nullrichtung (Vulkan legt sie nicht fest) in Richtung +x und verworfen, mit Fehlerbits in allen vier
        // Komponenten.
        precise float length2 = a.x * a.x;
        precise float term = a.y * a.y;
        length2 = length2 + term;
        term = a.z * a.z;
        length2 = length2 + term;
        bool wild = uv_program_infinite(a.x) || uv_program_infinite(a.y) || uv_program_infinite(a.z)
                    || length2 == 0.0;
        vec4 texel = uv_program_cube(p, wild ? vec3(1.0, 0.0, 0.0) : a.xyz);
        tb = (ba & 7u) != 0u || wild ? 15u : 0u;
        t = wild ? vec4(0.0) : texel;
        break;
    }
    case UV_OP_CUBE_BIAS: {
        // Dasselbe mit b.x als Mip-Bias zusätzlich zur impliziten Ableitung (kein absoluter LOD). Ein nicht
        // endlicher Bias scheitert wie eine ungültige Richtung; die Stufe Licht liest ohne Ableitungen Stufe 0.
        precise float length2 = a.x * a.x;
        precise float term = a.y * a.y;
        length2 = length2 + term;
        term = a.z * a.z;
        length2 = length2 + term;
        bool wild = uv_program_infinite(a.x) || uv_program_infinite(a.y) || uv_program_infinite(a.z)
                    || length2 == 0.0 || uv_program_infinite(b.x);
        vec4 texel = uv_program_cube_bias(p, wild ? vec3(1.0, 0.0, 0.0) : a.xyz, b.x);
        tb = (ba & 7u) != 0u || (bb & 1u) != 0u || wild ? 15u : 0u;
        t = wild ? vec4(0.0) : texel;
        break;
    }
    case UV_OP_SCENE_DEPTH: {
        // Tiefenkopie nach dem deckenden Durchgang an a.xy, roh in r.x, w = 0. Wie sample läuft die Abtastung in
        // jedem Bildpunkt; an einer nicht endlichen Koordinate und ohne Kopie (scene_depth_bad) scheitert sie in allen
        // vier Komponenten, der Wert wird dann verworfen.
        bool wild = inputs.scene_depth_bad || uv_program_infinite(a.x) || uv_program_infinite(a.y);
        float depth = uv_program_scene_depth(wild ? vec2(0.0) : a.xy).x;
        tb = (ba & 3u) != 0u || wild ? 15u : 0u;
        t = wild ? vec4(0.0) : vec4(depth, 0.0, 0.0, 0.0);
        break;
    }
#ifdef UV_PROGRAM_NO_CLIP
    // Decals (decals.frag) kennen weder Bildschirmlage noch Projektionsgrößen: beide scheitern dort.
    case UV_OP_CLIP:
    case UV_OP_PROJECTION:
        tb = 15u;
        break;
#else
    case UV_OP_CLIP:
        // Homogene Bildschirmlage des Bildpunkts (x, y, z, w), auf jedem Teil mit Programm.
        t = inputs.clip;
        break;
    case UV_OP_PROJECTION:
        // Nah- und Ferngrenze sowie der Ausschnitt (near, far, aspect, 0), auf jedem Teil mit Programm.
        t = inputs.projection;
        break;
#endif
    case UV_OP_POW:
    case UV_OP_SQRT:
    case UV_OP_EXP:
    case UV_OP_LOG:
    case UV_OP_ATAN2: {
        // Je Komponente; Bits der Quellen (b nur bei pow und atan2) und eigene bei verlassenem Bereich.
        bool binary = op == UV_OP_POW || op == UV_OP_ATAN2;
        for (uint k = 0u; k < 4u; k++) {
            bool wild;
            t[k] = uv_program_math(op, a[k], b[k], wild);
            tb |= wild ? (1u << k) : 0u;
        }
        tb |= ba | (binary ? bb : 0u);
        break;
    }
    case UV_OP_VERTEX_COLOR: t = inputs.vertex_color; break;
    case UV_OP_SCREEN_UV: t = vec4(inputs.screen_uv, 0.0, 0.0); break;
    case UV_OP_SCENE_DISTANCE: {
        // Abstand der Szene hinter dem eigenen Bildpunkt entlang der Blickachse in x; ohne Kopie scheitert er in
        // allen vier Komponenten.
        float distance = inputs.scene_depth_bad ? 0.0 : uv_program_scene_distance();
        tb = inputs.scene_depth_bad ? 15u : 0u;
        t = vec4(distance, 0.0, 0.0, 0.0);
        break;
    }
    case UV_OP_OBJECT: t = vec4(inputs.object, 0.0); break;
    case UV_OP_WORLD: t = vec4(inputs.world, 0.0); break;
    case UV_OP_WORLD_NORMAL: t = vec4(inputs.world_normal, 0.0); break;
    case UV_OP_ATTRIBUTE: t = uv_program_attribute(p); break;
#ifdef UV_PROGRAM_SKIN_DIRECTION
    case UV_OP_SKIN_DIRECTION: t = uv_program_skin_direction(p); break;
#elif defined(UV_PROGRAM_FULL)
    // Das Rechenorakel erhält bereits verformte Richtungen in den ersten beiden Attributplätzen.
    case UV_OP_SKIN_DIRECTION: t = vec4(uv_program_attribute(p).xyz, 0.0); break;
#endif
    case UV_OP_MODEL: {
        // Zeilen der linearen Modellmatrix mal a.xyz, je Zeile ((m1·x + m2·y) + m3·z), w = 0; Bits aus a.xyz.
        mat3 m = uv_program_model();
        for (int k = 0; k < 3; k++) {
            sum = m[0][k] * a.x;
            part = m[1][k] * a.y;
            sum = sum + part;
            part = m[2][k] * a.z;
            t[k] = sum + part;
        }
        t.w = 0.0;
        tb = (ba & 7u) != 0u ? 7u : 0u;
        break;
    }
    case UV_OP_MAP: t = uv_program_map_texel(p); break;
    case UV_OP_PARAM: t = uv_program_param(p); break;
    case UV_OP_DYN: t = uv_program_dyn(p); break;
    case UV_OP_BASE_COLOR: t = inputs.base_color; break;
#if defined(UV_LIGHT_PROGRAMS) || defined(UV_PROGRAM_FULL)
    // Eingaben der Stufe Licht (w = 0), ohne Fehlerbits.
    case UV_OP_SHADING_NORMAL: t = vec4(inputs.shading_normal, 0.0); break;
    case UV_OP_LIGHT: t = vec4(inputs.light, 0.0); break;
#endif
    case UV_OP_SELECT: {
        // Je Komponente: Bedingung a endlich und ≥ 0 (auch −0) wählt b, sonst (negativ, NaN, ±∞) die dritte Quelle;
        // Bits der Bedingung und des gewählten Operanden.
        vec4 c = uv_program_get(s >> 6u, r0, r1, r2, r3, r4, r5, r6, r7);
        uint bc = (bad >> (4u * ((s >> 6u) & 7u))) & 15u;
        for (uint k = 0u; k < 4u; k++) {
            bool second = !uv_program_infinite(a[k]) && a[k] >= 0.0;
            t[k] = second ? b[k] : c[k];
            tb |= (((ba | (second ? bb : bc)) >> k) & 1u) << k;
        }
        break;
    }
    default:
        tb = 15u;
        break;
    }
}

#define UV_STEP_NAME uv_program_step
#include "uv_program_step.glsl"
#undef UV_STEP_NAME
#ifdef UV_SPECIAL_SHORT
#define UV_STEP_ORDINARY
#define UV_STEP_NAME uv_program_step_ordinary
#include "uv_program_step.glsl"
#undef UV_STEP_NAME
#undef UV_STEP_ORDINARY
#define UV_STEP_HEAVY
#define UV_STEP_NAME uv_program_step_procedural
#include "uv_program_step.glsl"
#undef UV_STEP_NAME
#undef UV_STEP_HEAVY
#endif

// Längenquadrat links nach rechts, dann a / Wurzel je Komponente (wie normalize oben und uv_frame32 im Orakel); zero
// bei Längenquadrat null (dann unverändert).
vec3 uv_program_unit(vec3 a, out bool zero) {
    precise float sum, part;
    sum = a.x * a.x;
    part = a.y * a.y;
    sum = sum + part;
    part = a.z * a.z;
    sum = sum + part;
    zero = sum == 0.0;
    if (zero) return a;
    part = sqrt(sum);
    precise vec3 unit = a / part;
    return unit;
}

// Basis für `basis` mit den Spalten T, B, N aus der interpolierten Normale und Tangente (xyz, w); dieselben
// Schritte wie uv_frame32 in src/assets/uv_programs.f90. kind 1 native: N und T je normiert, B = (N × T) · w, ohne
// Orthogonalisieren. kind 2 engine: die Basis der Normalenkarte (mapped_normal in mesh.frag): T gegen N orthogonalisiert
// und normiert, B = (N × T) · w mit interpolierter Händigkeit (interpolated), sonst · sign(w). bad: Nullrichtung, T
// verschwindet an N (Längenquadrat höchstens 1e-12) oder ohne interpolated |w| ≤ 0,5.
mat3 uv_program_frame(uint kind, vec3 normal, vec4 tangent, bool interpolated, out bool bad) {
    bool zero;
    precise float d, q;
    precise vec3 n = uv_program_unit(normal, zero);
    precise vec3 t = tangent.xyz;
    precise vec3 b;
    float w = tangent.w;
    bad = zero;
    if (kind == 2u) {
        d = n.x * t.x;
        q = n.y * t.y;
        d = d + q;
        q = n.z * t.z;
        d = d + q;
        precise vec3 along = n * d;
        t = t - along;
        d = t.x * t.x;
        q = t.y * t.y;
        d = d + q;
        q = t.z * t.z;
        d = d + q;
        bad = bad || !(d > 1e-12);
        if (!interpolated) {
            bad = bad || !(abs(w) > 0.5);
            w = w < 0.0 ? -1.0 : 1.0;
        }
    }
    t = uv_program_unit(t, zero);
    bad = bad || zero;
    d = n.y * t.z;
    q = n.z * t.y;
    b.x = d - q;
    d = n.z * t.x;
    q = n.x * t.z;
    b.y = d - q;
    d = n.x * t.y;
    q = n.y * t.x;
    b.z = d - q;
    b = b * w;
    return bad ? mat3(0.0) : mat3(t, b, n);
}

// Ergebnis aus Register reg: dessen xy, oder das feste Fehlerergebnis (0, 0) mit failed, wenn x oder y ein Fehlerbit
// tragen oder nicht endlich sind.
vec2 uv_program_result(uint reg, vec4 r0, vec4 r1, vec4 r2, vec4 r3, vec4 r4, vec4 r5, vec4 r6, vec4 r7, uint bad,
                       out bool failed) {
    vec4 result = uv_program_get(reg, r0, r1, r2, r3, r4, r5, r6, r7);
    failed = ((bad >> (4u * (reg & 7u))) & 3u) != 0u || uv_program_infinite(result.x)
             || uv_program_infinite(result.y);
    return failed ? vec2(0.0) : result.xy;
}

// Ergebnis eines Eckpunktprogramms: der ganze Vierer aus Register reg, oder (0, 0, 0, 0) mit failed, wenn eine
// der vier Komponenten ein Fehlerbit trägt oder nicht endlich ist.
vec4 uv_program_result4(uint reg, vec4 r0, vec4 r1, vec4 r2, vec4 r3, vec4 r4, vec4 r5, vec4 r6, vec4 r7, uint bad,
                        out bool failed) {
    vec4 result = uv_program_get(reg, r0, r1, r2, r3, r4, r5, r6, r7);
    failed = ((bad >> (4u * (reg & 7u))) & 15u) != 0u || uv_program_infinite(result.x)
             || uv_program_infinite(result.y) || uv_program_infinite(result.z) || uv_program_infinite(result.w);
    return failed ? vec4(0.0) : result;
}

// Ausgang der Art kind eines Materialprogramms aus Register reg: albedo, final und surface alle vier Komponenten,
// emission, normal und normal-world xyz; trägt eine davon ein Fehlerbit oder ist nicht endlich, das feste Fehlerergebnis (albedo
// (0, 0, 0, 1), sonst null) mit failed.
vec4 uv_program_output(uint reg, uint kind, vec4 r0, vec4 r1, vec4 r2, vec4 r3, vec4 r4, vec4 r5, vec4 r6, vec4 r7,
                       uint bad, out bool failed) {
    vec4 result = uv_program_get(reg, r0, r1, r2, r3, r4, r5, r6, r7);
    uint reach = (kind == UV_OUT_EMISSION || kind == UV_OUT_NORMAL || kind == UV_OUT_NORMAL_WORLD) ? 7u : 15u;
    failed = (((bad >> (4u * (reg & 7u))) & reach) != 0u) || uv_program_infinite(result.x)
             || uv_program_infinite(result.y) || uv_program_infinite(result.z)
             || (reach == 15u && uv_program_infinite(result.w));
    return failed ? (kind == UV_OUT_ALBEDO ? vec4(0.0, 0.0, 0.0, 1.0) : vec4(0.0)) : result;
}

#ifndef UV_SPECIALIZED
// Führt das Eckpunktprogramm aus, das word nennt (Platz 1..256; ab Bit 16 der Ausgang 0..3 eines Programms mit
// mehreren Eckpunktausgängen). failed: festes Fehlerergebnis (0, 0, 0, 0).
vec4 uv_program_run4(uint word, UvProgramInputs inputs, out bool failed) {
    uint slot = word & 0xffffu;
    uvec4 head = uv_program_word(slot - 1u);
    vec4 r0 = vec4(0.0), r1 = vec4(0.0), r2 = vec4(0.0), r3 = vec4(0.0);
    vec4 r4 = vec4(0.0), r5 = vec4(0.0), r6 = vec4(0.0), r7 = vec4(0.0);
    uint bad = 0u;
    for (uint i = 0u; i < head.y; i++) {
        uvec4 ins = uv_program_word(head.x + i);
        uv_program_step(ins.x, ins.y, ins.z, ins.w, head.z, inputs, r0, r1, r2, r3, r4, r5, r6, r7, bad);
    }
    return uv_program_result4(uv_program_register(head.w, word >> 16u), r0, r1, r2, r3, r4, r5, r6, r7, bad, failed);
}

// Rechnet das Programm auf Platz slot (1..256) in die Register (ein Schritt für UV- und Farbprogramme, damit der
// Interpreter in mesh.frag die Schleife nur einmal enthält); head ist das vierte Wort seines Kopfs.
void uv_program_execute(uint slot, UvProgramInputs inputs, out vec4 r0, out vec4 r1, out vec4 r2, out vec4 r3,
                        out vec4 r4, out vec4 r5, out vec4 r6, out vec4 r7, out uint bad, out uint head) {
    uvec4 h = uv_program_word(slot - 1u);
    r0 = vec4(0.0); r1 = vec4(0.0); r2 = vec4(0.0); r3 = vec4(0.0);
    r4 = vec4(0.0); r5 = vec4(0.0); r6 = vec4(0.0); r7 = vec4(0.0);
    bad = 0u;
    head = h.w;
    for (uint i = 0u; i < h.y; i++) {
        uvec4 ins = uv_program_word(h.x + i);
        uv_program_step(ins.x, ins.y, ins.z, ins.w, h.z, inputs, r0, r1, r2, r3, r4, r5, r6, r7, bad);
    }
}
#endif
