#version 450
// texelFetch auf eine Textur ohne Sampler (der Atlas des Tiefenfelds, probe_field.glsl unter PROBES).
#extension GL_EXT_samplerless_texture_functions : require

// Spiegelungen im Bildraum: Für glatte Flächen wandert ein Strahl in Spiegelrichtung durch das fertige Bild der
// Szene und sucht, wo er hinter die sichtbare Tiefe taucht; die Farbe dort ist die Spiegelung. Gesehen wird nur,
// was auch im Bild ist; sonst bleibt die Spiegelung des Himmels aus mesh.frag stehen. Gerechnet wird bei halber
// Auflösung; volume_apply.frag legt das Ergebnis zum Bild dazu.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D depth_map;
layout(set = 2, binding = 1) uniform sampler2D scene_map;
// Was mesh.frag über jede Fläche hinterlegt: rg die Normale (gestaucht), b der Anteil, den sie senkrecht
// betrachtet spiegelt (mit Glanzverdeckung gepackt), a ihre Glätte (0: stumpf oder nichts).
layout(set = 2, binding = 2) uniform sampler2D surface_map;

#ifdef PROBES
// Reflexionsproben (reflection_probe.glsl): die Würfel aller Proben einer Tabelle als ein Cube-Array.
layout(set = 2, binding = 3) uniform samplerCubeArray probe_cubes;
// Messpunkte wie in mesh.frag: Der Rückfall, den die Probe ersetzt, enthält ihre Sicht auf den Himmel (seen).
layout(set = 2, binding = 4) uniform sampler3D probes;
// Mit Reflexionsproben liest der Rückfall auch das Tiefenfeld; seine Atlastextur liegt hinter allen Samplern (ohne
// Sampler, siehe probe_field.glsl).
#define FIELD_ATLAS_BINDING 5
#endif
#include "lighting.glsl"
#include "reflection_surface.glsl"

layout(set = 3, binding = 1) uniform Reflect {
    mat4 view_projection;
    vec4 lens;          // x nah, y fern, z Stärke, w Reichweite der Strahlen
#ifdef PROBES
    vec4 probe_info;        // x Zahl der Proben, y höchste Stufe des Arrays
    vec4 probe_rows[96];    // je Probe drei Vierer (reflection_probe.glsl)
#endif
} reflection;

const int STEPS = 28;
const float LEAST_GLOSS = 0.3;
#ifdef PROBES
// Unter LEAST_GLOSS läuft kein Strahl mehr, die Probe aber schon: Raues spiegelt seine Umgebung statt des Himmels.
const float PROBE_LEAST_GLOSS = 0.05;
#include "reflection_probe.glsl"
#endif

vec3 unpack_normal(vec2 packed) {
    vec2 f = packed * 2.0 - 1.0;
    vec3 n = vec3(f.x, 1.0 - abs(f.x) - abs(f.y), f.y);
    float t = clamp(-n.y, 0.0, 1.0);
    n.x += n.x >= 0.0 ? -t : t;
    n.z += n.z >= 0.0 ? -t : t;
    return normalize(n);
}

float linear_depth(vec2 uv) {
    float d = texture(depth_map, uv).r;
    return reflection.lens.x * reflection.lens.y / (reflection.lens.y - d * (reflection.lens.y - reflection.lens.x));
}

void main() {
    vec2 uv = vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5);
#ifdef PROBES
    // Genau der Bildpunkt, den reflect_apply_probes.frag dieser Stelle zuschreibt: Die Mitte eines Bildpunkts halber
    // Auflösung liegt auf der Ecke von vier vollen; dort entschied sonst die Rundung, und beide Shader lasen an der Fußlinie
    // verschiedene Flächen.
    ivec2 own = min(ivec2(gl_FragCoord.xy) * 2 + 1, textureSize(surface_map, 0) - 1);
    vec4 surface = texelFetch(surface_map, own, 0);
    float own_depth = texelFetch(depth_map, own, 0).r;
#else
    vec4 surface = texture(surface_map, uv);
#endif
    float gloss = surface.a;
    out_color = vec4(0.0);
#ifdef PROBES
    if (gloss < PROBE_LEAST_GLOSS || own_depth >= 1.0) return;
#else
    if (gloss < LEAST_GLOSS || texture(depth_map, uv).r >= 1.0) return;
#endif

    vec3 ray = lighting.view_forward.xyz + in_screen.x * lighting.view_right.xyz + in_screen.y * lighting.view_up.xyz;
#ifdef PROBES
    vec3 position = lighting.camera_position.xyz
        + ray * (reflection.lens.x * reflection.lens.y / (reflection.lens.y - own_depth * (reflection.lens.y - reflection.lens.x)));
#else
    vec3 position = lighting.camera_position.xyz + ray * linear_depth(uv);
#endif
    vec3 n = unpack_normal(surface.rg);
    vec3 view = normalize(ray);
    vec3 mirrored = reflect(view, n);
    // Flach betrachtet spiegelt alles stärker (Schlick).
    float facing = max(dot(-view, n), 0.0);
    float share = surface.b;
    float specular_ao = 1.0;
    bool occluded = share < 0.0;
    if (occluded) {
        vec2 properties = unpack_reflection_surface(share);
        share = properties.x;
        specular_ao = properties.y;
        if (specular_ao == 0.0) return;
    }
    float fresnel = share + (1.0 - share) * pow(1.0 - facing, 5.0);
    if (occluded) fresnel *= specular_ao;

    float reach = reflection.lens.w;
    float jitter = noise_pixel_hash(gl_FragCoord.xy);
    vec3 found = vec3(0.0);
    float weight = 0.0;
    float before = 0.0;
    float screen_gain = max(reflection.lens.z - 1.0, 0.0);
#ifdef PROBES
    int steps = STEPS;
    // Ohne Spiegelungen im Bildraum (Stärke 0) tragen allein die Proben: kein Strahl, keine Kosten dafür.
    if (gloss < LEAST_GLOSS || reflection.lens.z <= 0.0) steps = 0;
    for (int i = 0; i < steps; i++) {
#else
    for (int i = 0; i < STEPS; i++) {
#endif
        // Die Schritte werden mit der Entfernung länger: nah genau, fern grob.
        float along = reach * pow((float(i) + jitter) / float(STEPS), 1.6);
        vec4 clip = reflection.view_projection * vec4(position + n * 0.05 + mirrored * along, 1.0);
        if (clip.w <= 0.0) break;
        vec2 screen = clip.xy / clip.w;
        if (max(abs(screen.x), abs(screen.y)) >= 1.0) break;
        vec2 at = vec2(screen.x * 0.5 + 0.5, 0.5 - screen.y * 0.5);
        float behind = clip.w - linear_depth(at);
        // Getroffen, wenn der Strahl knapp hinter der sichtbaren Fläche liegt; viel weiter dahinter heißt: Er läuft
        // hinter etwas vorbei, über das das Bild nichts weiß.
        if (behind > 0.0 && behind < 0.4 + 1.5 * (along - before)) {
#ifdef REFINE
            // Zwischen dem letzten freien Schritt und diesem genauer suchen (fünf Halbierungen).
            float low = before;
            float high = along;
            for (int k = 0; k < 5; k++) {
                float middle = 0.5 * (low + high);
                vec4 probe = reflection.view_projection * vec4(position + n * 0.05 + mirrored * middle, 1.0);
                vec2 probe_at = vec2(probe.x / probe.w * 0.5 + 0.5, 0.5 - probe.y / probe.w * 0.5);
                if (probe.w > 0.0 && probe.w > linear_depth(probe_at)) high = middle;
                else low = middle;
            }
            along = high;
            clip = reflection.view_projection * vec4(position + n * 0.05 + mirrored * along, 1.0);
            screen = clip.xy / clip.w;
            at = vec2(screen.x * 0.5 + 0.5, 0.5 - screen.y * 0.5);
#endif
            // Zum Bildrand und zum Ende der Reichweite hin blendet die Spiegelung aus, statt abzureißen.
            float edge = 1.0 - smoothstep(0.75, 1.0, max(abs(screen.x), abs(screen.y)));
            weight = edge * (1.0 - smoothstep(0.7, 1.0, along / reach));
            found = texture(scene_map, at).rgb;
            break;
        }
        before = along;
    }
#ifdef PROBES
    // Reihenfolge: Der Bildraum trägt sein Gewicht mal der Stärke (höchstens 1), die Probe füllt, was daran fehlt,
    // der Himmel den Rest. Die Proben hängen nicht an der Stärke: Bei 0 tragen sie allein.
    float covered = min(reflection.lens.z, 1.0) * weight;
    vec4 probe = vec4(0.0);
    // Unter der Schwelle zum Strahl und bis 0,05 läuft die Probe stetig aus, statt an einer Rauheitskarte abzureißen.
    if (covered < 1.0) probe = reflection_probe(position, n, mirrored, gloss);
    if (weight <= 0.0 && probe.a <= 0.0) return;
#else
    if (weight <= 0.0) return;
#endif
    // An die Stelle der Himmelsspiegelung, die mesh.frag hier schon eingerechnet hat, tritt die gefundene Farbe.
    vec3 sky = lighting.sky_zenith.w > 0.5 ? sky_gradient(mirrored) : vec3(0.0);
    // Über 1 wird nur die Trefferfarbe des Bildraums verstärkt; der abgezogene Himmel behält sein Mischgewicht.
    vec3 replacement = found - sky;
    if (screen_gain > 0.0) replacement += screen_gain * found;
    float found_part = min(reflection.lens.z, 1.0) * fresnel * gloss * gloss * weight;
#ifdef PROBES
    // Der Bildraum wie ohne Proben. Die Probe tritt an die Stelle dessen, was mesh.frag schon eingerechnet hat
    // (mesh_fallback), mit dem Anteil, mit dem es dort steht; nichts bleibt doppelt, und das Bild wird nicht negativ.
    float probe_part = (1.0 - covered) * probe.a * probe_fade(gloss) * probe_reflectance(share, gloss, facing);
    if (occluded) probe_part *= specular_ao;
    vec3 fallback = vec3(0.0);
    if (probe_part > 0.0) fallback = mesh_fallback(position, n, mirrored, gloss);
    // Der Rückfall steht in mesh.frag schon hinter dem Dunst, also auch das, was an seine Stelle tritt.
    vec3 fog_dir = position - lighting.camera_position.xyz;
    float fog_away = length(fog_dir);
    fog_dir /= max(fog_away, 1e-4);
    vec3 through = with_fog(vec3(1.0), fog_dir, fog_away) - with_fog(vec3(0.0), fog_dir, fog_away);
    out_color = vec4(max(found_part * replacement + probe_part * through * (probe.rgb - fallback), -texture(scene_map, uv).rgb), 0.0);
#else
    out_color = vec4(found_part * replacement, 0.0);
#endif
}
