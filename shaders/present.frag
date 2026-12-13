#version 450

// Bringt das fertige Bild in ein Fenster, dessen Treiber keine lineare Swapchain anbietet: Dort schreibt die Karte
// die Werte, wie sie kommen, statt sie für den Bildschirm umzurechnen. Diese Umrechnung (linear nach sRGB) macht
// dann dieser Durchgang; sonst wäre das Bild zu dunkel. Mit linearer Swapchain läuft er nicht.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

// Das fertige Bild; die Textur ist im sRGB-Format, gelesen kommen also lineare Werte.
layout(set = 2, binding = 0) uniform sampler2D image;

void main() {
    vec3 linear = texture(image, vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5)).rgb;
    // Die Kurve von sRGB: unten gerade, darüber eine Potenz.
    vec3 low = linear * 12.92;
    vec3 high = 1.055 * pow(max(linear, vec3(0.0)), vec3(1.0 / 2.4)) - 0.055;
    out_color = vec4(mix(low, high, step(vec3(0.0031308), linear)), 1.0);
}
