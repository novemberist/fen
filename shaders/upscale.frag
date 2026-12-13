#version 450

layout(location = 0) out vec4 out_color;
layout(set = 2, binding = 0) uniform sampler2D image;
layout(set = 3, binding = 0) uniform Canvas {
    vec4 rectangle;
    vec4 border_mode;
    vec4 scroll;
} canvas;

#ifdef PIXEL_HUD
layout(set = 2, binding = 1) uniform sampler2D overlay;
#endif
#include "upscale_filter.glsl"

void main() {
    ivec2 p = ivec2(gl_FragCoord.xy) - ivec2(canvas.rectangle.xy);
    ivec2 size = ivec2(canvas.rectangle.zw);
    if (any(lessThan(p, ivec2(0))) || any(greaterThanEqual(p, size))) {
        out_color = vec4(canvas.border_mode.rgb, 1.0);
        return;
    }
    ivec2 source = textureSize(image, 0);
    vec2 step_size = (vec2(source) - 2.0 * canvas.scroll.z) / size;
    vec2 offset = canvas.scroll.xy + canvas.scroll.zz;
    out_color = vec4(sample_canvas(image, p, step_size, offset, int(canvas.border_mode.w)).rgb, 1.0);
#ifdef PIXEL_HUD
    vec4 hud = sample_canvas(overlay, p, step_size, vec2(0), int(canvas.border_mode.w));
    out_color.rgb = hud.rgb + out_color.rgb * (1.0 - hud.a);
#endif
}
