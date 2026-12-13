#version 450
#extension GL_GOOGLE_include_directive : require

// Gezielte Flares: wie viel jeder Quelle zu sehen ist, 0 bis 1, in ein Bild von 32 × 1 Punkten (Punkt i: Quelle i).
// Neun feste Proben über die projizierte Scheibe vergleichen mit der aktuellen Tiefe der Szene in derselben
// Projektionstiefe; Proben außerhalb des Bildes zählen nicht als frei. Die Sonne sieht nur, wo die Tiefe noch leer ist
// (Himmel), und nimmt dazu den Durchlass der Wolken und des Horizonts ihrer Scheibe, wie der jeweilige Himmel ihn
// zeichnet (sky.frag, atmosphere_sky.frag). Kein Verlauf: verdeckt heißt sofort 0.
// Rechnung auf der CPU und Verträge: src/render/flares.f90.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

#include "lighting.glsl"
#define ATM_FRAGMENT
#define AIR_UNIFORM 1
#include "atmosphere_model.glsl"

layout(set = 2, binding = 0) uniform sampler2D depth;

const int FLARE_SOURCES = 32;

layout(set = 3, binding = 2) uniform Flares {
    // x Zahl der Quellen, y fester Vorhalt der Tiefe, z relativer Vorhalt, w Himmel: 0 aus, 1 sky.frag, 2 Atmosphäre
    vec4 settings;
    // je Quelle: xy Mitte im Bild (−1..1, y oben), z Tiefe der Vorderseite, w Art (0 keine, 1 Ort, 2 Sonne)
    vec4 place[FLARE_SOURCES];
    // je Quelle: x Radius in Bildpunkten der Szene, y Randfenster
    vec4 extent[FLARE_SOURCES];
} flares;

// Was von der Sonnenscheibe in Richtung d durch Horizont und Wolken kommt, 0 bis 1.
float sun_through(vec3 d) {
    if (flares.settings.w > 1.5) {
        // Atmosphäre: hinter dem Boden nichts.
        vec3 p = vec3(0.0, ATM_RADIUS + atmosphere.eye.x, 0.0);
        if (atm_ground(p, d)) return 0.0;
        if (lighting.clouds.x <= 0.0 || lighting.camera_position.y >= lighting.clouds.y) return 1.0;
        float radius = ATM_RADIUS + max(atmosphere.cloud_base.x * 0.001, 0.001);
        float reach = atm_exit(p, d, radius) * 1000.0;
        if (reach <= 0.0 || reach > 30000.0) return 1.0;
        float amount = cloud_amount(lighting.camera_position.xz + d.xz * reach, 5);
        return exp(-7.0 * amount);
    }
    // Himmel aus sky.frag (with_clouds): Die Scheibe endet knapp unter dem Horizont.
    if (d.y < -0.02) return 0.0;
    if (flares.settings.w < 0.5) return 1.0;
    if (lighting.clouds.x <= 0.0 || d.y <= 0.005) return 1.0;
    float reach = (lighting.clouds.y - lighting.camera_position.y) / (d.y + 0.14 * (1.0 - d.y));
    if (reach <= 0.0) return 1.0;
    float threshold = cloud_threshold();
    float amount = smoothstep(threshold, threshold + 0.2, cloud_shape(lighting.camera_position.xz + d.xz * reach, 5));
    if (amount <= 0.0) return 1.0;
    float cover = 1.0 - exp(-3.5 * amount);
    float low = smoothstep(0.005, 0.07, d.y);
    return exp(-14.0 * amount * low) * (1.0 - cover * low);
}

void main() {
    int source = int(gl_FragCoord.x);
    out_color = vec4(0.0);
    if (source >= int(flares.settings.x)) return;
    vec4 place = flares.place[source];
    if (place.w < 0.5) return;
    ivec2 size = textureSize(depth, 0);
    float radius = flares.extent[source].x;
    // Mitte und acht Proben auf 0,7 des Radius, im Abstand von 45 Grad.
    const vec2 pattern[9] = vec2[9](vec2(0.0), vec2(0.7, 0.0), vec2(0.495, 0.495), vec2(0.0, 0.7),
                                    vec2(-0.495, 0.495), vec2(-0.7, 0.0), vec2(-0.495, -0.495), vec2(0.0, -0.7),
                                    vec2(0.495, -0.495));
    float seen = 0.0;
    for (int i = 0; i < 9; i++) {
        // Bildpunkte der Szene: x nach rechts, y nach unten.
        vec2 at = vec2(place.x * 0.5 + 0.5, 0.5 - place.y * 0.5) * vec2(size) + pattern[i] * radius;
        if (at.x < 0.0 || at.y < 0.0 || at.x >= float(size.x) || at.y >= float(size.y)) continue;
        float scene_depth = texelFetch(depth, ivec2(at), 0).r;
        if (place.w > 1.5) {
            // Sonne: nur vor leerem Himmel (die Tiefe ist dort noch die gelöschte 1).
            if (scene_depth < 1.0) continue;
            vec2 screen = vec2(at.x / float(size.x), 1.0 - at.y / float(size.y)) * 2.0 - 1.0;
            vec3 d = normalize(lighting.view_forward.xyz + screen.x * lighting.view_right.xyz
                               + screen.y * lighting.view_up.xyz);
            seen += sun_through(d);
        } else if (scene_depth >= place.z - flares.settings.y - place.z * flares.settings.z) {
            seen += 1.0;
        }
    }
    out_color = vec4(seen / 9.0 * flares.extent[source].y, 0.0, 0.0, 1.0);
}
