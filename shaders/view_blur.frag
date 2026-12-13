#version 450
// Separierbare Gauß-Mittelung: neun Abtastungen je Richtung, Randwerte geklemmt vom Sampler.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;
layout(set = 2, binding = 0) uniform sampler2D image;
layout(set = 3, binding = 0) uniform Blur { vec4 step_size; vec4 unused; } blur;
void main() {
    vec2 uv = vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5);
    vec2 delta = blur.step_size.xy * 0.25;
    vec3 color = texture(image, uv).rgb * 0.2270270270;
    const float weights[4] = float[4](0.1945945946, 0.1216216216, 0.0540540541, 0.0162162162);
    for (int i = 1; i <= 4; ++i)
        color += weights[i-1] * (texture(image, uv + delta * i).rgb + texture(image, uv - delta * i).rgb);
    out_color = vec4(color, 1.0);
}
