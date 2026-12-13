#version 450

// Volumetrischer Nebel: Für jeden Bildpunkt (bei halber Auflösung) wandert ein Strahl von der Kamera bis zur
// Szene und sammelt das Licht, das der Dunst auf dem Weg zum Auge streut: von der Sonne (mit ihrem Schatten, so
// entstehen Lichtbahnen), von Punktlichtern und Strahlern (ihre Kegel werden sichtbar) und etwas vom Himmel.
// Ergebnis: gestreutes Licht und, in der Deckkraft, der Anteil der Szene, der noch durchkommt; volume_apply.frag
// legt beides über das Bild.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D depth_map;
layout(set = 2, binding = 1) uniform sampler2DShadow shadow_map;

#include "lighting.glsl"

// Lichter und ihr Gitter (Aufbau in src/scene/light_cells.f90); hier hinter zwei Texturen.
layout(std430, set = 2, binding = 2) readonly buffer LightData {
    float value[];
} light_data;

#include "lamps.glsl"

layout(set = 3, binding = 1) uniform Volume {
    vec4 lens;          // z nah, w fern
    vec4 settings;      // x Dichte je Einheit, y Reichweite, z Stärke der Vorwärtsstreuung zur Sonne (0 bis 1)
} volume;

const int STEPS = 24;
// Dicke der Dunstschicht über der Kamera.
const float LAYER = 25.0;
// Anteil des Lichts, den der Dunst in eine Richtung streut, wenn er nach allen Seiten gleich streut.
const float EVEN = 0.0796;

// Licht der Punktlichter und Strahler am Punkt, aus der Zelle des Gitters, ohne ihre Schatten. Dicht am Licht
// steigt die Helligkeit steil an; einzelne Proben dort ergäben helle Punkte, deshalb die abgeflachte Abnahme.
vec3 lamps_at(vec3 position) {
    int base, records;
    int count = lamp_count(position, base, records);
    vec3 total = vec3(0.0);
    for (int i = 0; i < count; i++) {
        vec3 toward;
        int record = lamp_record(base, records, i);
        total += lamp_light(record, position, 4.0, toward);
    }
    return total;
}

void main() {
    vec2 uv = vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5);
    float d = texture(depth_map, uv).r;
    float near = volume.lens.z;
    float far = volume.lens.w;
    // Abstand entlang der Blickachse; der Himmel liegt jenseits der Reichweite.
    float z = d >= 1.0 ? far : near * far / (far - d * (far - near));
    float reach = min(z, volume.settings.y);

    // Der Strahl durch den Bildpunkt, so lang, dass ein Schritt um 1 entlang der Blickachse einem Vielfachen von 1
    // entspricht (wie in sky.frag).
    vec3 ray = lighting.view_forward.xyz + in_screen.x * lighting.view_right.xyz + in_screen.y * lighting.view_up.xyz;
    float stretch = length(ray);
    vec3 direction = ray / stretch;
    // Der Dunst liegt als Schicht über dem Boden, bis LAYER über der Kamera. Ein Blick nach oben verlässt sie
    // bald: So verdeckt Nebel die Straße hinunter die Ferne, aber nicht den Himmel.
    if (direction.y > 1e-3) reach = min(reach, LAYER / (direction.y * stretch));
    float step_length = reach * stretch / float(STEPS);
    float density = volume.settings.x;

    // Zur Sonne hin streut Dunst stärker (Henyey-Greenstein).
    float g = volume.settings.z;
    float toward = dot(direction, lighting.sun_direction.xyz);
    float forward = (1.0 - g * g) / (12.566 * pow(max(1.0 + g * g - 2.0 * g * toward, 1e-3), 1.5));
    vec3 sky = lighting.sky_zenith.w > 0.5 ? sky_irradiance(vec3(0.0, 1.0, 0.0)) : lighting.ambient.rgb;

    // Der erste Schritt beginnt je Bildpunkt an anderer Stelle; das verteilt die Stufen als feines Rauschen.
    // (Das Muster wiederholt sich nach wenigen Bildpunkten nicht; volume_apply.frag mittelt über mehrere.)
    float jitter = noise_pixel_hash(gl_FragCoord.xy);
    vec3 scattered = vec3(0.0);
    float passing = 1.0;
    float fade = exp(-density * step_length);
    for (int i = 0; i < STEPS; i++) {
        vec3 position = lighting.camera_position.xyz + ray * (reach * (float(i) + jitter) / float(STEPS));
        vec3 light = lighting.sun_color.rgb * sun_tap(position) * cloud_shadow(position) * forward + (lamps_at(position) + sky) * EVEN;
        scattered += passing * light * density * step_length;
        passing *= fade;
    }
    out_color = vec4(scattered, passing);
}
