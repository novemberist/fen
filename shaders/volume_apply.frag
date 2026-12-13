#version 450

// Legt den volumetrischen Nebel über die Szene: Das gestreute Licht kommt dazu, die Szene bleibt zu dem Anteil,
// den der Dunst durchlässt (die Pipeline mischt mit der Deckkraft als Faktor für das Vorhandene).
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D volume_map;

void main() {
    vec2 uv = vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5);
    // Das Bild ist mit wenigen, je Bildpunkt versetzten Schritten gerechnet; neun Proben im Quadrat glätten das
    // Rauschen, das davon bleibt. Nebel und Spiegelungen auf nasser Straße haben keine scharfen Kanten, die dabei
    // verloren gingen.
    // Genau ein Bildpunkt Abstand: Das Versatzmuster ist so gebaut, dass je neun Nachbarn alle Stufen abdecken.
    vec2 texel = 1.0 / vec2(textureSize(volume_map, 0));
    vec4 sum = vec4(0.0);
    for (int x = -1; x <= 1; x++) {
        for (int y = -1; y <= 1; y++) {
            sum += texture(volume_map, uv + vec2(x, y) * texel);
        }
    }
    out_color = sum / 9.0;
}
