#version 450
#extension GL_GOOGLE_include_directive : require
#include "exposure_percentile.glsl"
// Erster Schritt der Messung mit Ausreißergrenze: ein Ziel von EXPOSURE_BINS × 1 Bildpunkten, je Bildpunkt eine
// Klasse. Jeder liest dieselben 32 × 32 Proben des Lograsters wie die übrigen Messungen und zählt nur die seiner
// Klasse: Die Klassen laufen nebeneinander, und keine Rechnung schreibt in ein Feld mit wechselndem Index.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;
layout(set = 2, binding = 0) uniform sampler2D raster;
void main() {
    int bin = int(gl_FragCoord.x);
    float count = 0.0;
    float sum = 0.0;
    for (int x = 0; x < 32; x++) {
        for (int y = 0; y < 32; y++) {
            float value = texture(raster, (vec2(x, y) + 0.5) / 32.0).r;
            if (exposure_bin(value) == bin) {
                count += 1.0;
                sum += value;
            }
        }
    }
    out_color = vec4(count, sum, 0.0, 1.0);
}
