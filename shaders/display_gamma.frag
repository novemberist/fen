#version 450

// Ausgabegamma: Ausgabe = Bildschirmwert^g, nach Tonwertkurve und sRGB-Kodierung. Der Durchgang läuft nur, wenn g
// nicht 1 ist; sonst zeichnet der Abschluss der Nachbearbeitung direkt ins Ziel.
// Das Bild ist im sRGB-Format, gelesen kommen also lineare Werte; geschrieben wird in ein Ziel im sRGB-Format, das
// sie wieder kodiert.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D image;

layout(set = 3, binding = 0) uniform Gamma {
    vec4 settings;      // x: das Gamma
} gamma;

// Die Kurve von sRGB, wie sie das Ziel beim Schreiben anwendet.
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
    // In Bildschirmwerten potenzieren, nicht linear: Das Gamma eines Bildschirms wirkt nach der Kodierung.
    vec3 screen = srgb_encode(clamp(texture(image, uv).rgb, vec3(0.0), vec3(1.0)));
    out_color = vec4(srgb_decode(pow(screen, vec3(gamma.settings.x))), 1.0);
}
