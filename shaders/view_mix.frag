#version 450
// Blickwirkungen nach der Tonwertkurve: linear mischen, Text und Debug-Linien kommen erst danach.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;
layout(set = 2, binding = 0) uniform sampler2D image;
layout(set = 2, binding = 1) uniform sampler2D softened;
layout(set = 2, binding = 2) uniform sampler2D held;
layout(set = 3, binding = 0) uniform View { vec4 strength; vec4 unused; } view;
void main() {
    vec2 uv = vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5);
    vec3 color = texture(image, uv).rgb;
    if (view.strength.x > 0.0) color = mix(color, texture(softened, uv).rgb, view.strength.x);
    if (view.strength.y > 0.0) color = mix(color, texture(held, uv).rgb, view.strength.y);
    out_color = vec4(color, 1.0);
}
