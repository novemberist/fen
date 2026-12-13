#version 450

// Leuchten heller Stellen, Abstieg: verkleinert das Bild auf die Hälfte und zeichnet dabei weich. Die erste Stufe
// lässt nur durch, was nach der Belichtung heller ist als die Schwelle.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D source;

layout(set = 3, binding = 0) uniform Bloom {
    // x, y: Größe eines Texels der Quelle; z Schwelle (0: alles durchlassen); w Belichtung aus dem Skript. Die
    // anpassende Belichtung zählt hier bewusst nicht: Was leuchtet, ist eine Eigenschaft der Szene. Sonst bekäme
    // ein besonnter Boden einen breiten Schein, sobald sich das Bild im Schatten aufhellt.
    vec4 settings;
} bloom;

void main() {
    vec2 uv = vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5);
    vec2 t = bloom.settings.xy;
    vec3 color = texture(source, uv).rgb * 4.0
               + texture(source, uv + vec2(-t.x, -t.y)).rgb + texture(source, uv + vec2(t.x, -t.y)).rgb
               + texture(source, uv + vec2(-t.x, t.y)).rgb + texture(source, uv + vec2(t.x, t.y)).rgb;
    color = max(color / 8.0, vec3(0.0));
    if (bloom.settings.z > 0.0) {
        color *= bloom.settings.w;
        float peak = max(color.r, max(color.g, color.b));
        // Nur der Überschuss über der Schwelle leuchtet; sehr helle Einzelpunkte werden begrenzt, sonst flackern sie.
        color *= max(peak - bloom.settings.z, 0.0) / max(peak, 1e-4);
        color = min(color, vec3(32.0));
    }
    out_color = vec4(color, 1.0);
}
