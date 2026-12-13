// Reflexionsproben im Reflexionsweg: Welche zwei Proben eine Stelle vertreten und was sie zeigen. Eingebunden von
// reflect.frag mit -DPROBES, nach dem Block Reflect (probe_info, probe_rows) und dem Sampler probe_cubes. Gegenstück
// zur Rechnung in src/scene/reflection_probes.f90: Wer hier etwas ändert, ändert es dort. Je Probe drei Vierer:
// Mittelpunkt und höchste Stufe ihrer Kette, untere Ecke und Übergangsbreite, obere Ecke und Gewicht.

const float PROBE_NEAR_SOFTENING = 0.01;
const float PROBE_LEAST_FACING = 0.05;
const float PROBE_SMALLEST_AXIS = 1.0e-6;

// Dieselbe Abfrage wie mesh.frag, wenn der Atlas des Tiefenfelds in der Textur liegt (mesh_fallback).
#include "probe_field.glsl"

// 1 in der Hülle, außerhalb je Achse linear auf 0 über blend mal Hüllgröße. skin: was die Lage aus der Tiefe auf diese
// Entfernung rauscht; ein Boden genau auf der Hülle liegt damit sicher drinnen.
float probe_cover(vec3 p, vec3 low, vec3 high, float blend, float skin) {
    vec3 outside = max(max(low - p, p - high) - vec3(skin), vec3(0.0));
    if (blend <= 0.0) return all(lessThanEqual(outside, vec3(0.0))) ? 1.0 : 0.0;
    vec3 share = outside / (blend * (high - low));
    return max(1.0 - max(share.x, max(share.y, share.z)), 0.0);
}

// Wo der Strahl die Hülle verlässt, von der Probe aus gesehen; verfehlt er sie, bleibt es bei r.
vec3 probe_parallax(vec3 p, vec3 r, vec3 center, vec3 low, vec3 high) {
    vec3 toward = r;
    if (abs(toward.x) < PROBE_SMALLEST_AXIS) toward.x = toward.x < 0.0 ? -PROBE_SMALLEST_AXIS : PROBE_SMALLEST_AXIS;
    if (abs(toward.y) < PROBE_SMALLEST_AXIS) toward.y = toward.y < 0.0 ? -PROBE_SMALLEST_AXIS : PROBE_SMALLEST_AXIS;
    if (abs(toward.z) < PROBE_SMALLEST_AXIS) toward.z = toward.z < 0.0 ? -PROBE_SMALLEST_AXIS : PROBE_SMALLEST_AXIS;
    vec3 first = (low - p) / toward;
    vec3 second = (high - p) / toward;
    vec3 nearer = min(first, second);
    vec3 farther = max(first, second);
    float enter = max(nearer.x, max(nearer.y, nearer.z));
    float leave = min(farther.x, min(farther.y, farther.z));
    if (leave < max(enter, 0.0)) return r;
    vec3 spot = p + r * leave - center;
    float length_of_spot = length(spot);
    return length_of_spot > 1.0e-5 ? spot / length_of_spot : r;
}

vec3 probe_read(int k, vec3 p, vec3 r, float gloss) {
    vec4 center = reflection.probe_rows[3 * k];
    vec3 direction = probe_parallax(p, r, center.xyz, reflection.probe_rows[3 * k + 1].xyz, reflection.probe_rows[3 * k + 2].xyz);
    // Die Glätte wählt in der Kette der Probe; eine kürzere Kette liegt im Array weiter hinten.
    float lod = (1.0 - gloss) * center.w + (reflection.probe_info.y - center.w);
    return textureLod(probe_cubes, vec4(direction, float(k)), lod).rgb;
}

// Farbe der Mischung aus den zwei tragenden Proben, a ihre Bedeckung (0: nur Himmel). Beide Gewichte mindern um das
// drittgrößte: So erscheint eine dritte Probe nie mit einem Sprung. Eine Probe hinter der Fläche zählt kaum, aber nicht
// null: Die abgewandte Seite einer Kugel sieht sonst den Himmel.
vec4 reflection_probe(vec3 p, vec3 n, vec3 r, float gloss) {
    int count = int(reflection.probe_info.x);
    float skin = 0.02 + 0.002 * distance(p, lighting.camera_position.xyz);
    int first = -1, second = -1;
    float best = 0.0, next_best = 0.0, third = 0.0, cover_first = 0.0, cover_second = 0.0;
    for (int k = 0; k < count; k++) {
        vec4 low = reflection.probe_rows[3 * k + 1];
        vec4 high = reflection.probe_rows[3 * k + 2];
        float cover = probe_cover(p, low.xyz, high.xyz, low.w, skin);
        if (cover <= 0.0) continue;
        vec3 toward = reflection.probe_rows[3 * k].xyz - p;
        float distance_of_probe = length(toward);
        float weight = distance_of_probe > 1.0e-4 ? max(dot(n, toward) / distance_of_probe, PROBE_LEAST_FACING) : 1.0;
        weight *= cover * high.w / (distance_of_probe * distance_of_probe + PROBE_NEAR_SOFTENING);
        if (weight > best) {
            third = next_best; next_best = best; best = weight;
            second = first; first = k;
            cover_second = cover_first; cover_first = cover;
        } else if (weight > next_best) {
            third = next_best; next_best = weight;
            second = k; cover_second = cover;
        } else if (weight > third) {
            third = weight;
        }
    }
    if (first < 0) return vec4(0.0);
    float a = best - third;
    float b = next_best - third;
    float mixed = a + b > 0.0 ? b / (a + b) : 0.5;
    vec3 color = probe_read(first, p, r, gloss);
    if (second >= 0 && mixed > 0.0) color = mix(color, probe_read(second, p, r, gloss), mixed);
    return vec4(color, mix(cover_first, cover_second, mixed));
}

// Anteil, mit dem mesh.frag den Rückfall eingerechnet hat (reflectance dort), aus der Oberflächenkarte: f0 = share,
// Rauheit = 1 - gloss. Genau für f90 = 1 und unbuntes f0.
float probe_reflectance(float share, float gloss, float facing) {
    float grazing = pow(1.0 - facing, 5.0);
    return share + (max(gloss, share) - share) * grazing;
}

float probe_fade(float gloss) {
    return clamp((gloss - PROBE_LEAST_GLOSS) / PROBE_LEAST_GLOSS, 0.0, 1.0);
}

// Was mesh.frag als mirrored rechnet: dieselben Ausdrücke, auch ohne Himmel (dann das Licht der Messpunkte), mit
// seen = 1 ohne Messpunkte; im Dunkeln (seen 0) wird also nichts abgezogen. Mit Atlas nimmt es dieselbe Abfrage wie
// mesh.frag (probe_field.glsl): Ohne Sichtbarkeitsgewicht zöge es mehr ab, als dort eingerechnet wurde.
vec3 mesh_fallback(vec3 position, vec3 n, vec3 mirrored, float gloss) {
    bool with_sky = lighting.sky_zenith.w > 0.5;
    bool with_grid = lighting.probe_origin.w > 0.5;
    if (!with_sky && !with_grid) return vec3(0.0);
    vec3 open_sky = with_sky ? sky_irradiance(n) : vec3(0.0);
    float seen = 1.0;
    vec3 around = open_sky;
    if (with_grid) {
        vec3 counts = lighting.probe_counts.xyz;
        float inside;
        vec3 baked;
        if (lighting.probe_counts.w > 0.5) {
            // Atlas des Tiefenfelds: dieselbe Abfrage wie probe_field_light in mesh.frag. Die
            // Normale der Fläche ohne Normalenkarte ist hier die einzige; der Blick geht zur Kamera.
            baked = probe_field_light(position, n, n, normalize(lighting.camera_position.xyz - position), inside);
        } else {
            vec3 cell = (position + n * lighting.probe_spacing.w - lighting.probe_origin.xyz) / lighting.probe_spacing.xyz;
            vec3 beyond = max(max(-cell, cell - (counts - 1.0)), vec3(0.0));
            inside = 1.0 - clamp(max(beyond.x, max(beyond.y, beyond.z)), 0.0, 1.0);
            vec3 at = (clamp(cell, vec3(0.0), counts - 1.0) + 0.5) / counts;
            vec3 weight = n * n;
            vec3 block = vec3(0.0, 2.0, 4.0) + vec3(lessThan(n, vec3(0.0)));
            baked = weight.x * texture(probes, vec3((at.x + block.x) / 6.0, at.y, at.z)).rgb
                  + weight.y * texture(probes, vec3((at.x + block.y) / 6.0, at.y, at.z)).rgb
                  + weight.z * texture(probes, vec3((at.x + block.z) / 6.0, at.y, at.z)).rgb;
        }
        around = mix(open_sky, baked, inside);
        float sky_level = dot(open_sky, vec3(0.3333));
        float least_sky = 1e-3;
        if (sky_level > least_sky) seen = mix(1.0, clamp(dot(baked, vec3(0.3333)) / sky_level, 0.0, 1.0), inside);
    }
    if (!with_sky) {
        return around;
    }
    vec3 result = mix(sky_gradient(mirrored), open_sky, 1.0 - gloss) * seen;
    return result;
}
