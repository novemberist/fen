#version 450

// SMAA 1x, dritter Durchgang: mischt jeden Bildpunkt mit dem Nachbarn, den die Gewichte nennen (smaa.glsl,
// SMAANeighborhoodBlendingPS). Liest das Bild nach der Tonwertkurve linear und schreibt in ein sRGB-Ziel.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D color_image;
layout(set = 2, binding = 1) uniform sampler2D weights_image;

#include "smaa_setup.glsl"

void main() {
    vec2 texcoord = smaa_texcoord();
    vec4 offset;
    SMAANeighborhoodBlendingVS(texcoord, offset);
    out_color = vec4(SMAANeighborhoodBlendingPS(texcoord, offset, color_image, weights_image).rgb, 1.0);
}
