#version 450

// Leuchten heller Stellen, Aufstieg: vergrößert eine Stufe weich; die Pipeline addiert das Ergebnis auf die
// nächstgrößere Stufe.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D source;

layout(set = 3, binding = 0) uniform Bloom {
    vec4 settings;      // x, y: Größe eines Texels der Quelle
} bloom;

void main() {
    vec2 uv = vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5);
    vec2 t = bloom.settings.xy;
    vec3 color = texture(source, uv + vec2(-2.0 * t.x, 0.0)).rgb + texture(source, uv + vec2(2.0 * t.x, 0.0)).rgb
               + texture(source, uv + vec2(0.0, -2.0 * t.y)).rgb + texture(source, uv + vec2(0.0, 2.0 * t.y)).rgb
               + 2.0 * (texture(source, uv + vec2(-t.x, -t.y)).rgb + texture(source, uv + vec2(t.x, -t.y)).rgb
                        + texture(source, uv + vec2(-t.x, t.y)).rgb + texture(source, uv + vec2(t.x, t.y)).rgb);
    out_color = vec4(color / 12.0, 1.0);
}
