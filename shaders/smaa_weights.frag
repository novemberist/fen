#version 450

// SMAA 1x, zweiter Durchgang: Mischgewichte aus den Kanten, AreaTex und SearchTex (smaa.glsl,
// SMAABlendingWeightCalculationPS); ohne Kante ergibt jeder Bildpunkt die Gewichte 0.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_weights;

layout(set = 2, binding = 0) uniform sampler2D edges_image;
layout(set = 2, binding = 1) uniform sampler2D area_image;
layout(set = 2, binding = 2) uniform sampler2D search_image;

#include "smaa_setup.glsl"

void main() {
    vec2 texcoord = smaa_texcoord();
    vec2 pixcoord;
    vec4 offset[3];
    SMAABlendingWeightCalculationVS(texcoord, pixcoord, offset);
    out_weights = SMAABlendingWeightCalculationPS(texcoord, pixcoord, offset, edges_image, area_image, search_image,
                                                  vec4(0.0));
}
