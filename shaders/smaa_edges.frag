#version 450

// SMAA 1x, erster Durchgang: Kanten nach Helligkeit (smaa.glsl, SMAALumaEdgeDetectionPS) aus dem Bild nach der
// Tonwertkurve. Bildpunkte ohne Kante verwirft der Shader; das Ziel (RG8) wird vorher gelöscht.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_edges;

layout(set = 2, binding = 0) uniform sampler2D color_image;

#define SMAA_GAMMA_INPUT
#include "smaa_setup.glsl"

void main() {
    vec2 texcoord = smaa_texcoord();
    vec4 offset[3];
    SMAAEdgeDetectionVS(texcoord, offset);
    out_edges = vec4(SMAALumaEdgeDetectionPS(texcoord, offset, color_image), 0.0, 0.0);
}
