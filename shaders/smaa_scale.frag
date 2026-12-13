#version 450

// Nach SMAA 1x bei kleinerer Szene (scene_share < 1): bringt das geglättete Bild bilinear auf die Größe des Ziels.
// FXAA vergrößert im selben Durchgang; SMAA mischt an Bildpunkten der Szene und braucht dafür diesen eigenen.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D image;

layout(set = 3, binding = 0) uniform Scale {
    vec4 settings;      // ungenutzt; derselbe Block wie die übrigen Durchgänge des Abschlusses
} scale;

void main() {
    vec2 uv = vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5);
    out_color = vec4(texture(image, uv).rgb, 1.0);
}
