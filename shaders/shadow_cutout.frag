#version 450
#extension GL_GOOGLE_include_directive : require

// Schatten-Durchgang für ausgestanzte Materialien (Blätter, Gitter): Wo das Bild unter der Schwelle durchsichtig
// ist, entsteht kein Schatten. Dieselbe Prüfung wie in mesh.frag; eine Schwelle über 1 rastert (dither.glsl).
// Auch der Tiefenvorlauf der Decals (renderer_decals.f90) zeichnet damit.
layout(location = 0) in vec2 in_uv;

layout(set = 2, binding = 0) uniform sampler2D base_texture;

layout(set = 3, binding = 0) uniform Cutout {
    vec4 values;   // x: Deckkraft der Grundfarbe, y: Schwelle
} cutout;

#include "dither.glsl"

void main() {
    float alpha = texture(base_texture, in_uv).a * cutout.values.x;
    if (cutout.values.y > 1.0 ? dither_drops(alpha) : alpha < cutout.values.y) discard;
}
