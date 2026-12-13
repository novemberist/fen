#version 450

// Farbfilter bei Farbsehschwäche (Barrierefreiheit, nach Unreal r.Color.Deficiency.*), im Durchgang des
// Ausgabegammas (display_gamma.frag) am Ende der Nachbearbeitung. Läuft nur, wenn ein Filter gewählt ist; sonst
// zeichnet der Abschluss ohne ihn. Das Bild ist im sRGB-Format, gelesen kommen lineare Werte; geschrieben wird in
// ein Ziel im sRGB-Format, das sie wieder kodiert.
//
// Simulation vollständiger Dichromasie nach Brettel, Viénot und Mollon (1997): Projektion im LMS-Raum auf zwei
// Halbebenen durch die Unbuntachse, gewählt nach der Seite einer Trennebene. Die Matrizen für lineares sRGB sind die
// von libDaltonLens (Burrus, „Brettel 1997“), je Art zwei Matrizen und die Normale der Trennebene. Die Stärke mischt
// linear zwischen Bild und Projektion (Brettel kennt keine Abstufung; Anomalien sind damit nur angenähert).
// Korrektur (Daltonisierung nach Fidaner, Lin und Ozguven 2005): Der Fehler zwischen Bild und Simulation wird auf
// die Kanäle verschoben, die der Betrachter unterscheidet (bei Rot- und Grünblindheit nach Grün und Blau, bei
// Blaublindheit nach Rot und Grün), und zum Bild addiert.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D image;

layout(set = 3, binding = 0) uniform Vision {
    vec4 settings;      // x: Ausgabegamma, y: Art (1 Protanopie, 2 Deuteranopie, 3 Tritanopie), z: Weg (0 Korrektur, 1 Simulation), w: Stärke
} vision;

// GLSL-Matrizen spaltenweise: mat3(Spalte 1, Spalte 2, Spalte 3); die Zeilen der Quelle stehen quer.
const mat3 PROTAN_1 = mat3(0.14980, 0.10764, 0.00384, 1.19548, 0.84864, -0.00540, -0.34528, 0.04372, 1.00156);
const mat3 PROTAN_2 = mat3(0.14570, 0.10816, 0.00386, 1.16172, 0.85291, -0.00524, -0.30742, 0.03892, 1.00139);
const vec3 PROTAN_PLANE = vec3(0.00048, 0.00393, -0.00441);
const mat3 DEUTAN_1 = mat3(0.36477, 0.26294, -0.02006, 0.86381, 0.64245, 0.02728, -0.22858, 0.09462, 0.99278);
const mat3 DEUTAN_2 = mat3(0.37298, 0.25954, -0.01980, 0.88166, 0.63506, 0.02784, -0.25464, 0.10540, 0.99196);
const vec3 DEUTAN_PLANE = vec3(-0.00281, -0.00611, 0.00892);
const mat3 TRITAN_1 = mat3(1.01277, -0.01243, 0.07589, 0.13548, 0.86812, 0.80500, -0.14826, 0.14431, 0.11911);
const mat3 TRITAN_2 = mat3(0.93678, 0.06154, -0.37562, 0.18979, 0.81526, 1.12767, -0.12657, 0.12320, 0.24796);
const vec3 TRITAN_PLANE = vec3(0.03901, -0.02788, -0.01113);
// Verschiebung des Fehlers: Zeilen (0, 0, 0), (0,7, 1, 0), (0,7, 0, 1) bzw. (1, 0, 0,7), (0, 1, 0,7), (0, 0, 0).
const mat3 SHIFT_RED_GREEN = mat3(0.0, 0.7, 0.7,
                                  0.0, 1.0, 0.0,
                                  0.0, 0.0, 1.0);
const mat3 SHIFT_BLUE = mat3(1.0, 0.0, 0.0,
                             0.0, 1.0, 0.0,
                             0.7, 0.7, 0.0);

vec3 srgb_encode(vec3 linear) {
    vec3 low = linear * 12.92;
    vec3 high = 1.055 * pow(max(linear, vec3(0.0)), vec3(1.0 / 2.4)) - 0.055;
    return mix(low, high, step(vec3(0.0031308), linear));
}

vec3 srgb_decode(vec3 code) {
    vec3 low = code / 12.92;
    vec3 high = pow((max(code, vec3(0.0)) + 0.055) / 1.055, vec3(2.4));
    return mix(low, high, step(vec3(0.04045), code));
}

void main() {
    vec2 uv = vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5);
    vec3 color = clamp(texture(image, uv).rgb, vec3(0.0), vec3(1.0));
    int kind = int(vision.settings.y + 0.5);
    vec3 projected;
    if (kind == 1) {
        projected = (dot(color, PROTAN_PLANE) >= 0.0 ? PROTAN_1 : PROTAN_2) * color;
    } else if (kind == 2) {
        projected = (dot(color, DEUTAN_PLANE) >= 0.0 ? DEUTAN_1 : DEUTAN_2) * color;
    } else {
        projected = (dot(color, TRITAN_PLANE) >= 0.0 ? TRITAN_1 : TRITAN_2) * color;
    }
    vec3 seen = mix(color, projected, vision.settings.w);
    if (vision.settings.z > 0.5) {
        color = seen;
    } else {
        color = color + (kind == 3 ? SHIFT_BLUE : SHIFT_RED_GREEN) * (color - seen);
    }
    color = clamp(color, vec3(0.0), vec3(1.0));
    if (vision.settings.x != 1.0) {
        color = srgb_decode(pow(srgb_encode(color), vec3(vision.settings.x)));
    }
    out_color = vec4(color, 1.0);
}
