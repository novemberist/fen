
#include "noise.glsl"
#include "exposure_meter.glsl"

// Letzter Schritt des Bildes: bringt das Zwischenbild der Szene, dessen Helligkeiten über 1 hinausgehen dürfen, in
// den Bereich des Bildschirms.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D scene;
// Leuchten heller Stellen (schon belichtet) und Umgebungsverdeckung (1 frei, 0 verdeckt).
layout(set = 2, binding = 1) uniform sampler2D glow;
layout(set = 2, binding = 2) uniform sampler2D occlusion;
// Ein Bildpunkt: der gemerkte Mittelwert des Logarithmus der Helligkeit (Belichtungsmessung).
layout(set = 2, binding = 3) uniform sampler2D adapted;

#ifdef COLOR_LUT
#include "color_lut.glsl"
layout(set = 2, binding = 4) uniform sampler3D look_a;
layout(set = 2, binding = 5) uniform sampler3D look_b;
#endif

layout(set = 3, binding = 0) uniform Tone {
    // x Belichtung, y Art der Kurve: 0 keine, 1 neutral, 2 wie Film, 3 AgX; z Stärke des Leuchtens (0: aus),
    // w Stärke der Umgebungsverdeckung (0: aus)
    vec4 settings;
    // Anpassende Belichtung: x an (1) oder aus (0), y kleinster und z größter Faktor; w AgX-Look
    vec4 adaptation;
    // Spalten der Bradford-Matrix, danach Kontrast/Sättigung/EV-Faktor.
    vec4 balance_r;
    vec4 balance_g;
    vec4 balance_b;
    vec4 basic;
    vec4 lift;
    vec4 gamma;
    vec4 gain;
#ifdef COLOR_LUT
    // x/y Rastergröße (0: analytische Identität), z Gewicht, w Stärke.
    vec4 looks;
    vec4 dither; // Matrixgröße, Stärke und Kennzeichen der beiden indizierten Looks.
    vec4 dither_origin;
#endif
} tone;

// Neutral (nach der "PBR Neutral"-Kurve von Khronos, ohne deren Absenkung der Tiefen): Farben, deren hellster Kanal
// unter 0,76 liegt, bleiben genau, wie sie sind. Helleres läuft weich auf 1 zu und verliert dabei etwas Sättigung,
// statt hart abzuschneiden und umzukippen.
vec3 neutral(vec3 color) {
    const float start = 0.76;
    const float desaturation = 0.15;
    float peak = max(color.r, max(color.g, color.b));
    if (peak < start) return color;
    float d = 1.0 - start;
    float new_peak = 1.0 - d * d / (peak + d - start);
    color *= new_peak / peak;
    float g = 1.0 - 1.0 / (desaturation * (peak - new_peak) + 1.0);
    return mix(color, vec3(new_peak), g);
}

// Wie Film (Näherung der ACES-Kurve nach Narkowicz): mehr Kontrast, dunklere Tiefen, weiche Lichter.
vec3 filmic(vec3 x) {
    return clamp((x * (2.51 * x + 0.03)) / (x * (2.43 * x + 0.59) + 0.14), 0.0, 1.0);
}

// AgX: eigene analytische Umsetzung.
// Der Logbereich ist -10 bis +6,5 relativ zu 0,18 (absolut log2: -12,473931 bis +4,026069).
// Sigmoid mit Pivot (10/16,5; 0,18^(1/2,4)), Steigung 2,4 und Formpotenz 1,5 auf beiden Seiten.
// Abstand d = 2,4*|x-pivot| wird zu d/(1+(d/a)^1,5)^(2/3). a erzwingt die Endpunkte 0 und 1.
float agx_sigmoid(float x) {
    const float pivot = 0.6060606061;
    const float grey = 0.4894370896;
    float distance = 2.4 * abs(x - pivot);
    float scale = x < pivot ? 0.5656756067 : 0.7151982863;
    float bend = distance / pow(1.0 + pow(distance / scale, 1.5), 2.0 / 3.0);
    return x < pivot ? grey - bend : grey + bend;
}

vec3 agx(vec3 color) {
    // Aus D65-Primärfarben und veröffentlichten AgX-Parametern berechnet, Rec.709 -> Rec.2020 mit eingerechnet.
    // GLSL-Matrizen sind spaltenweise. Jede Zeile summiert sich auf 1: Grau bleibt neutral.
    const mat3 inset = mat3(0.5114297089, 0.1892312366, 0.1481144314,
                            0.4050809395, 0.7081197703, 0.2497845334,
                            0.0834893516, 0.1026489930, 0.6021010351);
    const mat3 outset = mat3(2.3875033505, -0.5554883447, -0.3800675097,
                            -1.2337667505, 1.6028832916, -0.4307489224,
                            -0.1537366000, -0.0473949470, 1.8108164320);
    // Negative Szenenwerte werden vor der Kurve abgeschnitten; hier zusätzlich log2(0) vermeiden.
    vec3 encoded = clamp((log2(max(inset * max(color, vec3(0.0)), vec3(0.00017578125)) / 0.18) + 10.0)
                         / 16.5, 0.0, 1.0);
    vec3 formed = clamp(vec3(agx_sigmoid(encoded.r), agx_sigmoid(encoded.g), agx_sigmoid(encoded.b)), 0.0, 1.0);
    // ASC-CDL-artiger Look: Steigung 1, Offset 0, Potenz 1,35 und Sättigung 1,4.
    // Grundfassung und Base Contrast sind identisch, wie None und Base Contrast in Blenders AgX-Auswahl.
    if (tone.adaptation.w > 0.5 && tone.adaptation.w < 1.5) {
        formed = pow(formed, vec3(1.35));
        float luma = dot(formed, vec3(0.2126, 0.7152, 0.0722));
        formed = clamp(vec3(luma) + 1.4 * (formed - vec3(luma)), 0.0, 1.0);
    }
    // Die AgX-Potenz 2,4 linearisiert vor der Ausgangsmatrix. Das sRGB-Ziel kodiert danach genau einmal.
    return clamp(outset * pow(formed, vec3(2.4)), 0.0, 1.0);
}

vec3 encode_srgb(vec3 c) {
    return mix(12.92 * c, 1.055 * pow(c, vec3(1.0 / 2.4)) - 0.055,
               step(vec3(0.0031308), c));
}
vec3 decode_srgb(vec3 s) {
    return mix(s / 12.92, pow((s + 0.055) / 1.055, vec3(2.4)), step(vec3(0.04045), s));
}
vec3 grade_hdr(vec3 c) {
    c = mat3(tone.balance_r.xyz, tone.balance_g.xyz, tone.balance_b.xyz) * c;
    if (tone.basic.x != 1.0) {
        vec3 q = log2(max(c, vec3(1e-6)) / 0.18);
        // Begrenzter HDR-Vertrag: auch bei extremem EV/Kontrast kein Floatüberlauf.
        c = 0.18 * exp2(min(q * tone.basic.x, vec3(log2(65504.0 / 0.18))));
    }
    if (tone.basic.y != 1.0) {
        float luma = dot(c, vec3(0.2126, 0.7152, 0.0722));
        c = vec3(luma) + tone.basic.y * (c - vec3(luma));
    }
    return clamp(c, vec3(0.0), vec3(65504.0));
}

void main() {
    // Texturkoordinaten haben den Ursprung links oben, die Bildkoordinaten haben y nach oben.
    vec2 uv = vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5);
    float exposure = tone.settings.x;
    float adapting = 1.0;
    // Anpassende Belichtung (Ausdruck und Zielgrau in exposure_meter.glsl).
    if (tone.adaptation.x > 0.5) {
        adapting = EXPOSURE_FACTOR(adapted, tone.adaptation);
        exposure *= adapting;
    }
    vec3 color = max(texture(scene, uv).rgb, vec3(0.0)) * exposure;
    if (tone.settings.w > 0.0) color *= mix(1.0, texture(occlusion, uv).r, tone.settings.w);
    // Das Leuchten ist mit der Belichtung aus dem Skript ausgewählt; heller oder dunkler wird es mit dem Bild.
    if (tone.settings.z > 0.0) color += texture(glow, uv).rgb * tone.settings.z * adapting;
    color = grade_hdr(color * tone.basic.z);
    if (tone.settings.y > 2.5) {
        color = agx(color);
    } else if (tone.settings.y > 1.5) {
        color = filmic(color);
    } else if (tone.settings.y > 0.5) {
        color = neutral(color);
    }
    // LGG im ausdrücklich sRGB-kodierten Raum, danach genau eine Ditherung an der Quantisierung.
    vec3 code = encode_srgb(clamp(color, vec3(0.0), vec3(1.0)));
    code = pow(max((code + tone.lift.xyz * (1.0 - code)) * tone.gain.xyz, vec3(0.0)),
               1.0 / tone.gamma.xyz);
#ifdef COLOR_LUT
    code = clamp(code, vec3(0.0), vec3(1.0));
    vec2 offsets = vec2(0.0);
    int size = int(tone.dither.x);
    if (size > 0 && tone.dither.y > 0.0) {
        ivec2 pixel = ivec2(floor(gl_FragCoord.xy + tone.dither_origin.xy));
        int rank = 0;
        for (int step = 1; step < size; step *= 2) {
            ivec2 bits = ivec2(notEqual(pixel & ivec2(step), ivec2(0)));
            rank = rank * 4 + 2 * (bits.x ^ bits.y) + bits.y;
        }
        float threshold = (float(rank) + 0.5) / float(size * size) - 0.5;
        offsets = tone.dither.zw * threshold * tone.dither.y;
    }
    code = sample_color_looks(code, look_a, look_b, tone.looks, offsets);
#endif
    float grain = tone.settings.w < 0.0 ? 0.0 : noise_pixel_hash(gl_FragCoord.xy) - 0.5;
    code = clamp(clamp(code, vec3(0.0), vec3(1.0)) + grain / 255.0, vec3(0.0), vec3(1.0));
    out_color = vec4(decode_srgb(code), 1.0);
}
