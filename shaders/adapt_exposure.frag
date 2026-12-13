#version 450
#extension GL_GOOGLE_include_directive : require
#include "exposure_adapt.glsl"
#include "exposure_meter.glsl"
// Belichtungsadaption: liest die bisherige Helligkeit aus dem 32-Bit-Verlauf, ohne Hardware-Alpha-Mischung.
// Mit EXPOSURE_PERCENTILE (adapt_exposure_percentile.frag.spv) misst er statt des Mittels aller Felder das Mittel
// zwischen zwei Anteilen der nach Helligkeit geordneten Felder (exposure_percentile.glsl), aus dem Histogramm
// von exposure_histogram.frag.
layout(location=0) in vec2 in_screen;
layout(location=0) out vec4 out_color;
layout(set=2,binding=0) uniform sampler2D raster;
layout(set=2,binding=1) uniform sampler2D history;
#ifdef EXPOSURE_PERCENTILE
#include "exposure_percentile.glsl"
// Hier liegt in raster das Histogramm aus exposure_histogram.frag: je Klasse x Zahl und y Summe.
layout(set=3,binding=0) uniform AdaptExposure {
    vec4 settings; // Dauer des Bildes, Zeit ins Helle, Zeit ins Dunkle, gültige History
    vec4 window;   // x, y: unterer und oberer Anteil der geordneten Felder
} adapt;
void main() {
    float counts[EXPOSURE_BINS];
    float sums[EXPOSURE_BINS];
    for (int b = 0; b < EXPOSURE_BINS; b++) {
        vec2 bin = texelFetch(raster, ivec2(b, 0), 0).rg;
        counts[b] = bin.x;
        sums[b] = bin.y;
    }
    float measured = exposure_trimmed_mean(counts, sums, EXPOSURE_RASTER_COUNT, adapt.window.x, adapt.window.y);
    float previous = texture(history,vec2(0.5)).r;
    float value = exposure_adapt(previous,measured,adapt.settings.x,
                                  adapt.settings.y,adapt.settings.z,adapt.settings.w>0.5);
    out_color=vec4(vec3(value),1.0);
}
#else
layout(set=3,binding=0) uniform AdaptExposure {
    vec4 settings; // Dauer des Bildes, Zeit ins Helle, Zeit ins Dunkle, gültige History
} adapt;
void main() {
    float sum = 0.0;
    EXPOSURE_RASTER_SUM(raster, sum)
    float previous = texture(history,vec2(0.5)).r;
    float value = exposure_adapt(previous,sum/EXPOSURE_RASTER_COUNT,adapt.settings.x,
                                  adapt.settings.y,adapt.settings.z,adapt.settings.w>0.5);
    out_color=vec4(vec3(value),1.0);
}
#endif
