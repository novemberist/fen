#version 450

// Linsendreck: moduliert die fertige erste Leuchtstufe B mit der festen Maske D zu B·(1 + k·D).
// Ziel und Quelle haben dieselbe Größe; B wird deshalb Punkt für Punkt gelesen, nicht gefiltert. Die Maske liegt
// bildfüllend über dem Ziel, (0, 0) links oben, als lineare Werte 0..1 mit Mipmaps. Das Grundbild bleibt unberührt:
// Ohne Leuchten trägt der Dreck nichts bei. Belichtung, Automatik und EV wirken später in der Tonwertkurve genau
// einmal auf das ganze Leuchten.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D glow;
layout(set = 2, binding = 1) uniform sampler2D dirt;

layout(set = 3, binding = 0) uniform Dirt {
    vec4 settings;      // x Stärke k (0 bis 2)
} lens;

void main() {
    vec2 uv = vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5);
    vec3 b = texelFetch(glow, ivec2(gl_FragCoord.xy), 0).rgb;
    out_color = vec4(b * (1.0 + lens.settings.x * texture(dirt, uv).r), 1.0);
}
