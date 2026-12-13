#version 450

// Kontrastadaptives Nachschärfen (CAS) nach dem öffentlich beschriebenen Verfahren von AMD FidelityFX
// (Contrast Adaptive Sharpening, FidelityFX CAS): ein Kreuz-Hochpass über die vier orthogonalen Nachbarn, eine
// Verstärkung, die mit dem Kontrast und dem Spielraum zu Schwarz und Weiß abnimmt, und eine Begrenzung auf die
// Spannweite der Nachbarschaft, damit nichts über die vorhandenen Werte hinausschießt. Eigene Umsetzung in GLSL,
// kein übernommener Quelltext. Gerechnet wird in sRGB-Codewerten, weil das Auge dort die Kanten sieht; die Textur
// liefert lineare Werte, das Ziel kodiert wieder sRGB.
// Läuft nach Kantenglättung und Vergrößern in der Größe des Ziels (mit Blickwirkungen in der Größe der Szene).
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D image;

layout(set = 3, binding = 0) uniform Sharpen {
    vec4 settings;      // x: Stärke 0..1, y, z: Größe eines Bildpunkts in Texturkoordinaten
} sharpening;

// Genaue sRGB-Kurve (wie sie die Hardware beim Lesen und Schreiben der Zwischenbilder benutzt).
vec3 encode_srgb(vec3 value) {
    value = clamp(value, vec3(0.0), vec3(1.0));
    return mix(12.92 * value, 1.055 * pow(value, vec3(1.0 / 2.4)) - 0.055,
               step(vec3(0.0031308), value));
}

vec3 decode_srgb(vec3 value) {
    value = clamp(value, vec3(0.0), vec3(1.0));
    return mix(value / 12.92, pow((value + 0.055) / 1.055, vec3(2.4)), step(vec3(0.04045), value));
}

void main() {
    vec2 uv = vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5);
    vec2 t = sharpening.settings.yz;
    // 3 x 3: a b c / d e f / g h i, e ist die Mitte.
    vec3 a = texture(image, uv + vec2(-t.x, -t.y)).rgb;
    vec3 b = texture(image, uv + vec2(0.0, -t.y)).rgb;
    vec3 c = texture(image, uv + vec2(t.x, -t.y)).rgb;
    vec3 d = texture(image, uv + vec2(-t.x, 0.0)).rgb;
    vec3 e = texture(image, uv).rgb;
    vec3 f = texture(image, uv + vec2(t.x, 0.0)).rgb;
    vec3 g = texture(image, uv + vec2(-t.x, t.y)).rgb;
    vec3 h = texture(image, uv + vec2(0.0, t.y)).rgb;
    vec3 i = texture(image, uv + vec2(t.x, t.y)).rgb;

    vec3 ea = encode_srgb(a);
    vec3 eb = encode_srgb(b);
    vec3 ec = encode_srgb(c);
    vec3 ed = encode_srgb(d);
    vec3 ee = encode_srgb(e);
    vec3 ef = encode_srgb(f);
    vec3 eg = encode_srgb(g);
    vec3 eh = encode_srgb(h);
    vec3 ei = encode_srgb(i);

    // Kreuz-Hochpass: die Mitte gegen das Mittel der vier orthogonalen Nachbarn.
    vec3 high = ee - (eb + ed + ef + eh) * 0.25;
    // Spannweite der ganzen Nachbarschaft samt Mitte: bis dorthin darf sich der Bildpunkt höchstens bewegen.
    vec3 low = min(min(min(ea, ec), min(eg, ei)), min(min(eb, ed), min(ef, min(eh, ee))));
    vec3 high_side = max(max(max(ea, ec), max(eg, ei)), max(max(eb, ed), max(ef, max(eh, ee))));
    // Spielraum nach Schwarz und nach Weiß, aus den vier orthogonalen Nachbarn. Beide Grenzen werden kleiner, wo
    // der örtliche Kontrast groß ist oder ein Nachbar nahe Schwarz beziehungsweise Weiß liegt; das ist der
    // kontrastadaptive Teil. Ein gemeinsamer Wert je Bildpunkt erhält die Farbtöne.
    vec3 near_low = min(min(eb, ed), min(ef, eh));
    vec3 near_high = max(max(eb, ed), max(ef, eh));
    vec3 room = min(near_low / max(near_high, vec3(1.0e-5)),
                    (1.0 - near_high) / max(1.0 - near_low, vec3(1.0e-5)));
    float gain = clamp(min(min(room.r, room.g), room.b), 0.0, 1.0) * sharpening.settings.x;

    vec3 result = clamp(ee + gain * high, low, high_side);

    // Flache Flächen gehen unverändert hindurch, auch das feste Dither des Tonwertdurchgangs (bis 1/255): Der
    // Hochpass daraus ist kein Motiv, und der Rundlauf sRGB -> linear -> sRGB entfällt.
    if (all(lessThanEqual(abs(high), vec3(1.5 / 255.0)))) {
        out_color = vec4(e, 1.0);
    } else {
        out_color = vec4(decode_srgb(result), 1.0);
    }
}
