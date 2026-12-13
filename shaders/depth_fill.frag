#version 450

// Bringt die Tiefe der Szene in eine Tiefe anderer Größe: Wird die Szene kleiner gerechnet als das Fenster
// (Auflösung der Szene, src/render/post.f90), brauchen die Linien der Debug-Ansichten, die in der Auflösung des
// Fensters gezeichnet werden, eine Tiefe in dessen Größe. Je Bildpunkt des Fensters die Tiefe des Bildpunkts der
// Szene, in dem er liegt (ohne zu mischen: Eine gemittelte Tiefe läge an Kanten zwischen vorn und hinten, wo nichts
// ist). Läuft nur, wenn beide Größen verschieden sind und es Linien gibt.
layout(location = 0) in vec2 in_screen;

layout(set = 2, binding = 0) uniform sampler2D depth_map;

void main() {
    gl_FragDepth = texture(depth_map, vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5)).r;
}
