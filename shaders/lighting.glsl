// Gemeinsamer Teil von mesh.frag und sky.frag: die Beleuchtung eines Frames und der prozedurale Himmel.
// Eingebunden mit #include; build.sh übersetzt mit dem Verzeichnis shaders als Suchpfad.

// Gitter der Lichter; entspricht src/scene/light_cells.f90.
const int LIGHT_HEADER_WORDS = 20;
const int CELL_HEADER_WORDS = 2;
const int HEIGHT_LAYERS = 8;
const float LAYER_HEIGHT = 3.0;
// Werte je Licht: 16 bis zu den Kennzeichen, dann sechs Werte der Lichtwelle, zwei frei.
const int LIGHT_FLOATS = 24;
// Schattenstufen der Sonne; entspricht SHADOW_CASCADES in src/render/pipelines.f90.
const int SHADOW_CASCADES = 4;
// Strahler mit Schatten; entspricht SPOT_SHADOWS dort.
const int SPOT_SHADOWS = 4;

layout(set = 3, binding = 0) uniform Lighting {
    vec4 camera_position;
    vec4 sun_direction;                        // Richtung zum Licht, Länge 1
    vec4 sun_color;
    vec4 ambient;                              // w: Anfang der Sätze der Bereiche im Lichtpuffer + 1 (0: keine)
    vec4 light_cells;                          // xy: Ecke des Gitters der Lichter (x, z), z: Zellgröße, w: Unterkante der Höhenschichten
    ivec4 counts;                              // x: Lichter, y: Diffusmodell, z: Datensatzanfang, w: 16*Modus + Weitzahl, +64 mit Lichtebenen
    mat4 shadow_matrix[SHADOW_CASCADES];       // je Stufe: Welt nach Schattenkarte
    vec4 shadow_cascade[SHADOW_CASCADES];      // xy Ecke des Felds in der Karte, z Texelbreite in der Welt, w Tiefenvorhalt
    vec4 shadow_settings;                      // x an oder aus, y Stärke, z Nässe der Welt (0 trocken bis 1 nass), w Weichheit der Sonnenschatten
    vec4 shadow_atlas;                         // xy: Größe des Felds einer Stufe in der Karte, zw: Größe eines Texels
    mat4 spot_matrix[SPOT_SHADOWS];            // je Strahler mit Schatten: Welt nach Schattenkarte
    vec4 sky_zenith;                           // Farbe senkrecht oben; w: Himmel an (1) oder aus (0)
    vec4 sky_horizon;                          // Farbe am Horizont; w: Kosinus des halben Sonnendurchmessers
    vec3 sky_ground;                           // Farbe unter dem Horizont
    // Blick der Kamera für den Himmel im Hintergrund: Die Richtung durch einen Bildpunkt (x, y von -1 bis 1) ist
    // view_forward + x * view_right + y * view_up.
    vec4 view_right;
    vec4 view_up;
    vec4 view_forward;
    vec4 fog;                                  // Farbe des Dunsts ohne Himmel; w: Dichte je Einheit (0: kein Dunst)
    vec4 probe_origin;                         // Ort des ersten Messpunkts; w: Messpunkte an (1) oder aus (0)
    vec4 probe_spacing;                        // Abstand der Messpunkte je Achse; w: Anheben entlang der Normale
    vec4 probe_counts;                         // Zahl der Messpunkte je Achse; w: 1, wenn der Atlas des Tiefenfelds in der Textur liegt
    ivec4 probe_ring;                          // Platz von Fensterindex 1 im Ring des Tiefenfelds je Achse; w frei
    vec4 clouds;                               // x Bedeckung (0 keine bis 1 geschlossen), y Höhe, z Größe, w Schatten am Boden
    vec3 cloud_drift;                          // xy: wie weit der Wind die Wolken getragen hat (in Größen), z: Wandel der Form
    vec4 fog_range;                            // linearer Nebel wie in Direct3D: x Anfang, y Ende (aus, wenn y <= x);
                                               // z Gewicht der Kompression vor dem MSAA-Auflösen (msaa_compress.glsl, 0 aus);
                                               // w > 0: Alpha-to-Coverage im Durchgang mit mehreren Abtastungen
    vec4 light_wave;                           // x: Zeit des Bildes in Sekunden für die Lichtwellen (lamps.glsl);
                                               // y > 0: der Dunst hat eine eigene Farbe (fog.rgb), auch mit Himmel
                                               // z > 0: Bereiche ohne Nebel (orthografische Kamera)
} lighting;

#define NOISE_CLOUD
#include "noise.glsl"
#undef NOISE_CLOUD

// Die Gestalt der Wolken über dem Ort (x, z) der Welt als Zahl um 0,5: wo sie hoch ist, steht Wolke. Der Ort
// wird vorher von einem groben Rauschen verzogen, das bricht jede Regelmäßigkeit.
float cloud_shape(vec2 place, int octaves) {
    vec2 p = place / lighting.clouds.z + lighting.cloud_drift.xy;
    p += 0.55 * (vec2(noise_cloud_noise(p * 0.37 + 11.3), noise_cloud_noise(p * 0.37 + 47.9)) - 0.5);
    return 0.5 + 1.7 * (noise_cloud_layers(p, octaves) - 0.5);
}

// Ab welcher Gestalt Wolke ist: Je mehr Bedeckung, desto niedriger; bei voller Bedeckung bleibt keine Lücke.
float cloud_threshold() {
    float cover = lighting.clouds.x;
    return 0.74 - 0.6 * cover - 0.3 * cover * cover * cover * cover;
}

// Wie dicht die Wolkenschicht über dem Ort (x, z) der Welt ist, von 0 (frei) bis 1.
float cloud_amount(vec2 place, int octaves) {
    if (lighting.clouds.x <= 0.0) return 0.0;
    float threshold = cloud_threshold();
    return smoothstep(threshold, threshold + 0.2, cloud_shape(place, octaves));
}

// Wie viel Sonne den Punkt position der Welt durch die Wolken erreicht (1: alles).
float cloud_shadow(vec3 position) {
    if (lighting.clouds.x <= 0.0 || lighting.clouds.w <= 0.0) return 1.0;
    vec3 to_sun = lighting.sun_direction.xyz;
    float rise = (lighting.clouds.y - position.y) / max(to_sun.y, 0.08);
    if (rise <= 0.0) return 1.0;
    return 1.0 - lighting.clouds.w * cloud_amount(position.xz + to_sun.xz * rise, 3);
}

// Farbe des Himmels in Richtung d (Länge 1), ohne Sonne: vom Horizont zum Zenit, darunter der Boden.
#ifndef ATMOSPHERE
vec3 sky_gradient(vec3 d) {
    if (d.y >= 0.0) {
        // Nahe am Horizont ändert sich die Farbe schnell, weiter oben kaum noch.
        return mix(lighting.sky_horizon.rgb, lighting.sky_zenith.rgb, pow(d.y, 0.45));
    }
    return mix(lighting.sky_horizon.rgb, lighting.sky_ground.rgb, smoothstep(0.0, 0.12, -d.y));
}

// Licht des Himmels, das eine Fläche mit Normale n aus ihrer ganzen Halbkugel erreicht (grob gemittelt).
vec3 sky_irradiance(vec3 n) {
    vec3 above = mix(lighting.sky_horizon.rgb, lighting.sky_zenith.rgb, 0.6);
    return mix(lighting.sky_ground.rgb, above, n.y * 0.5 + 0.5);
}

#endif

// Sonnenscheibe mit Schein, wie sie im Hintergrund erscheint.
vec3 sky_sun(vec3 d) {
    if (d.y < -0.02) return vec3(0.0);
    float toward = max(dot(d, lighting.sun_direction.xyz), 0.0);
    float edge = lighting.sky_horizon.w;
    float disc = smoothstep(edge, edge + (1.0 - edge) * 0.25, toward);
    float glow = 0.35 * pow(toward, 256.0) + 0.12 * pow(toward, 24.0);
    return lighting.sun_color.rgb * (4.0 * disc + glow);
}

// Umgebung je Bereich: mesh.frag nimmt für den Dunst die Werte der Entity (area_* dort, mit AREA_ENVIRONMENT vor dem
// Einbinden); alle übrigen Shader lesen den Uniform-Block.
#ifndef AREA_ENVIRONMENT
#define FOG_VALUE lighting.fog
#define FOG_RANGE lighting.fog_range
#define FOG_OWN lighting.light_wave.y
#define FOG_SUN lighting.sun_color.rgb
#endif

#ifdef ATMOSPHERE
#include "atmosphere_sample.glsl"
#else
// Wie viel von einem Punkt in dieser Entfernung durch den Dunst noch zu sehen ist (1: alles). Linearer Nebel (Anfang
// und Ende) hat Vorrang vor dem Dunst mit Dichte; ohne beides ist es genau 1.
float fog_clear(float distance_to_point) {
    if (FOG_RANGE.y > FOG_RANGE.x) {
        return clamp((FOG_RANGE.y - distance_to_point) / (FOG_RANGE.y - FOG_RANGE.x), 0.0, 1.0);
    } else if (FOG_VALUE.w > 0.0) {
        return exp(-distance_to_point * FOG_VALUE.w);
    }
    return 1.0;
}

// Dunst: mischt die Farbe eines Punkts mit der des Horizonts, je weiter er von der Kamera entfernt ist. to_point ist
// die Richtung von der Kamera zum Punkt (Länge 1). Zur Sonne hin ist der Dunst heller. Mit eigener Farbe
// (light_wave.y) gilt fog.rgb, auch mit Himmel und ohne Aufhellung zur Sonne.
vec3 with_fog(vec3 color, vec3 to_point, float distance_to_point) {
    if (FOG_VALUE.w <= 0.0 && FOG_RANGE.y <= FOG_RANGE.x) return color;
    vec3 haze = FOG_VALUE.rgb;
    if (lighting.sky_zenith.w > 0.5 && FOG_OWN <= 0.0) {
        haze = lighting.sky_horizon.rgb
             + FOG_SUN * 0.08 * pow(max(dot(to_point, lighting.sun_direction.xyz), 0.0), 8.0);
    }
    return mix(haze, color, fog_clear(distance_to_point));
}

#endif // ATMOSPHERE
