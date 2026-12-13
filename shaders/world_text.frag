#version 450

// Welttext: ein Zeichen einer SDF-Schrift in der Welt, unbeleuchtet. Die Deckung rechnet dieselbe Funktion wie die
// Oberfläche (sdf_glyph.glsl: Kante über einen Bildpunkt, vier Abtastungen beim Verkleinern, Ausblenden unter S/(4R)
// Bildpunkten je Geviert). Dazu blendet der Text nach der Entfernung aus
// (Look.fade, in Metern) und verblasst im Dunst wie ein Partikel (fog_clear; mit Atmosphäre Durchlass und Streulicht
// wie sprites.frag). Die Farbe ist linear, schon mit der Helligkeit malgenommen; ausgegeben wird sie mit der Deckung
// vormultipliziert. Beleuchtet (Look.shape.z = 1) nimmt sie das grobe Licht der Partikel dazu: Umgebung,
// Himmel von oben und die halbe Sonne, ohne Schatten und ohne Richtung (sprites.frag).
layout(location = 0) in vec2 in_uv;
layout(location = 1) in vec3 in_position;

layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D atlas;

layout(set = 3, binding = 1) uniform Look {
    vec4 color;   // Farbe mal Helligkeit (rgb), Deckkraft
    vec4 shape;   // Reichweite in Texeln, Gewicht in Texeln, beleuchtet (1) oder nicht (0)
    vec4 fade;    // nah, fern in Metern (fern <= nah: kein Ausblenden nach der Entfernung)
} look;

#ifdef ATMOSPHERE
#define AIR_BINDING 1
#define AIR_UNIFORM 2
#endif
#define WORLD_BINDING 3
#include "lighting.glsl"
#include "sdf_glyph.glsl"

void main() {
    float cover = sdf_coverage(atlas, in_uv, dFdx(in_uv), dFdy(in_uv), look.shape.x, look.shape.y);
    vec3 delta = in_position - lighting.camera_position.xyz;
    float distance_to_text = length(delta);
    if (look.fade.y > look.fade.x) cover *= clamp((look.fade.y - distance_to_text) / (look.fade.y - look.fade.x), 0.0, 1.0);
    cover *= look.color.a;
    if (cover <= 0.0) discard;
    vec3 color = look.color.rgb;
    if (look.shape.z > 0.5) {
        vec3 sky = lighting.sky_zenith.w > 0.5 ? sky_irradiance(vec3(0.0, 1.0, 0.0)) : vec3(0.0);
        color *= lighting.ambient.rgb + sky + 0.5 * lighting.sun_color.rgb;
    }
#ifdef ATMOSPHERE
    vec3 transmitted = air_transmission(delta);
    vec3 scattered = with_fog(vec3(0.0), normalize(delta), distance_to_text);
    out_color = vec4((color * transmitted + scattered) * cover, cover);
#else
    out_color = vec4(color, 1.0) * cover * fog_clear(distance_to_text);
#endif
}
