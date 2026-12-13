#version 450

// Ein Partikel: ein weiches rundes Scheibchen. Was nicht selbst leuchtet, bekommt das Licht der Szene in grober
// Näherung (Sonne und Himmel, ohne Schatten). Die Farbe ist schon mit der Deckkraft malgenommen; die Pipeline legt
// sie über das Bild und lässt davon stehen, was die Deckkraft nicht verdeckt.
layout(location = 0) in vec2 in_corner;
layout(location = 1) in vec4 in_color;
layout(location = 2) in float in_glow;
layout(location = 3) in vec3 in_position;
layout(location = 4) flat in float in_shape;

layout(location = 0) out vec4 out_color;

// Das Bild der Partikel dieser Gruppe (Quellen mit emitter_set_image); sonst irgendein Bild, das niemand liest.
layout(set = 2, binding = 0) uniform sampler2D image;

#ifdef ATMOSPHERE
#define AIR_BINDING 1
#define AIR_UNIFORM 1
#endif
#define WORLD_BINDING 3
#include "lighting.glsl"

void main() {
    float away = dot(in_corner, in_corner);
    // Mit Bild (Gestalt 3 und 4): Form und Farben kommen aus dem Bild, das ganze Viereck zählt.
    bool pictured = in_shape >= 3.0;
    if (!pictured && away >= 1.0) discard;
    // Zum Rand hin weich auslaufend.
    float soft = (1.0 - away) * (1.0 - away);
    // Als Ring (Aufschlag eines Tropfens): nur ein Band nahe dem Rand.
    if (in_shape >= 2.0) {
        float radius = sqrt(away);
        soft = smoothstep(0.55, 0.78, radius) * (1.0 - smoothstep(0.86, 1.0, radius));
    }
    vec3 sky = lighting.sky_zenith.w > 0.5 ? sky_irradiance(vec3(0.0, 1.0, 0.0)) : vec3(0.0);
    vec3 light = lighting.ambient.rgb + sky + 0.5 * lighting.sun_color.rgb;
    vec3 color = in_color.rgb * mix(light, vec3(1.0), in_glow);
    float cover = in_color.a;
    if (pictured) {
        // Die Farbe des Partikels ist schon mit seiner Deckkraft malgenommen; das Bild kommt mit seiner dazu.
        vec4 shown = texture(image, vec2(0.5 + 0.5 * in_corner.x, 0.5 - 0.5 * in_corner.y));
        color *= shown.rgb * shown.a;
        cover *= shown.a;
        soft = 1.0;
    }
    // Im Dunst verblasst ein Partikel mit der Entfernung, statt dessen Farbe anzunehmen.
    #ifdef ATMOSPHERE
    vec3 delta = in_position - lighting.camera_position.xyz;
    vec3 transmitted = air_transmission(delta);
    // Additives Licht bekommt nur T; deckende Partikel zusätzlich L mal ihrer Deckkraft.
    vec3 scattered = with_fog(vec3(0.0), normalize(delta), length(delta));
    out_color = vec4((color * transmitted + scattered * cover) * soft, cover * soft);
#else
    float clear = fog_clear(length(in_position - lighting.camera_position.xyz));
    out_color = vec4(color, cover) * soft * clear;
#endif
}
