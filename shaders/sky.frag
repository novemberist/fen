#version 450
#extension GL_GOOGLE_include_directive : require

// Prozeduraler Himmel als Hintergrund: Farbverlauf, Boden unter dem Horizont, Sonnenscheibe mit Schein.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

#include "lighting.glsl"
#ifdef MSAA_COMPRESS
// Fassung für den Durchgang mit mehreren Abtastungen: helle Werte gestaucht, msaa_compress.glsl; main heißt dafür
// sky_shade.
#include "msaa_compress.glsl"
#define main sky_shade
#endif

// Legt die Wolkenschicht über die Farbe des Himmels in Richtung d: Der Blick trifft die Schicht in ihrer Höhe,
// dort gibt das Rauschen die Dichte. Beleuchtet wird sie von der Sonne (zur Sonne hin dünner, also heller; dichte
// Stellen von unten dunkel) und vom Himmel; in der Ferne geht sie im Dunst des Horizonts auf.
// sky ist der Himmel selbst, lights das, was an ihm leuchtet (Sonnenscheibe): Das verschwindet schon hinter dünner
// Wolke ganz, statt als Scheibe durch die Decke zu scheinen.
vec3 with_clouds(vec3 sky, vec3 lights, vec3 d) {
    if (lighting.clouds.x <= 0.0 || d.y <= 0.005) return sky + lights;
    // Zum Horizont hin wölbt sich die Schicht wie eine Kuppel: Auf einer Ebene zögen sich ferne Wolken zu
    // dünnen Strichen.
    float reach = (lighting.clouds.y - lighting.camera_position.y) / (d.y + 0.14 * (1.0 - d.y));
    if (reach <= 0.0) return sky + lights;
    vec2 place = lighting.camera_position.xz + d.xz * reach;
    float shape = cloud_shape(place, 5);
    float threshold = cloud_threshold();
    float amount = smoothstep(threshold, threshold + 0.2, shape);
    if (amount <= 0.0) return sky + lights;
    // Wie viel Wolke zwischen dieser Stelle und der Sonne liegt: zwei Proben ein Stück in ihre Richtung.
    vec3 to_sun = lighting.sun_direction.xyz;
    vec2 toward = to_sun.xz / max(to_sun.y, 0.25) * lighting.clouds.z * 0.12;
    float thickness = amount + cloud_amount(place + toward, 3) + 0.5 * cloud_amount(place + 2.0 * toward, 3);
    // Wo die Gestalt weit über der Schwelle liegt, ist die Wolke schwer und von unten dunkel: Auch eine
    // geschlossene Decke hat so helle und dunkle Felder statt eines gleichmäßigen Graus.
    thickness *= 0.3 + 1.9 * clamp((shape - threshold) / 1.15, 0.0, 1.0);
    // Feines Rauschen gibt dem Inneren Ballen: mal dicker, mal dünner. Zwei Größen, die nicht ineinander aufgehen,
    // und ein verzogener Ort, damit sich nichts wiederholt.
    vec2 fine = place / lighting.clouds.z + lighting.cloud_drift.xy;
    fine += 0.3 * (vec2(noise_cloud_noise(fine * 1.3 + 3.1), noise_cloud_noise(fine * 1.3 + 19.7)) - 0.5);
    float billow = 0.6 * noise_cloud_layers(fine * 4.3, 3) + 0.4 * noise_cloud_layers(fine * 9.7 + 5.0, 2);
    thickness *= 0.4 + 1.2 * billow;
    float lit = exp(-0.42 * thickness);
    // Zwischen einzelnen Wolken kommt Licht von den Seiten und von unten hinein: Ihre schweren Stellen bleiben
    // heller als die einer geschlossenen Decke.
    float open_sky = 0.38 * (1.0 - smoothstep(0.75, 1.0, lighting.clouds.x));
    // Nicht überall gleich: Ein grobes Rauschen, größer als die Wolken selbst, macht manche schwer und dunkel
    // und lässt andere fast weiß.
    float tone = noise_cloud_layers((place / lighting.clouds.z + lighting.cloud_drift.xy) * 0.55 + 23.1, 2);
    open_sky *= clamp(3.2 * tone - 0.6, 0.0, 2.0);
    lit = open_sky + (1.0 - open_sky) * lit;
    // Gegen die Sonne gesehen leuchten dünne Ränder auf.
    float facing = max(dot(d, to_sun), 0.0);
    float rim = pow(facing, 6.0) * (1.0 - amount) * 1.5;
    vec3 from_sky = mix(lighting.sky_horizon.rgb, lighting.sky_zenith.rgb, 0.35);
    vec3 cloud = lighting.sun_color.rgb * (0.07 + 0.58 * lit + 0.6 * rim * lit) + from_sky * (0.3 + 0.5 * lit);
    // Wo die Sonne hinter der Wolke steht, schimmert sie matt: ein heller Fleck statt einer Scheibe, in
    // dünner Wolke kräftiger als in schwerer.
    cloud += lighting.sun_color.rgb * (0.9 * pow(facing, 220.0) + 0.25 * pow(facing, 30.0)) * exp(-0.5 * thickness);
    // Ferne Wolken verblassen zum Horizont hin.
    float haze = exp(-reach / (lighting.clouds.y * 14.0));
    cloud = mix(lighting.sky_horizon.rgb, cloud, haze);
    // Dichte Stellen decken ganz, die Ränder laufen weich aus.
    float cover = 1.0 - exp(-3.5 * amount);
    float low = smoothstep(0.005, 0.07, d.y);
    return mix(sky + lights * exp(-14.0 * amount * low), cloud, cover * low);
}

void main() {
    vec3 direction = normalize(lighting.view_forward.xyz + in_screen.x * lighting.view_right.xyz
                               + in_screen.y * lighting.view_up.xyz);
    out_color = vec4(with_clouds(sky_gradient(direction), sky_sun(direction), direction), 1.0);
}

#ifdef MSAA_COMPRESS
#undef main
void main() {
    sky_shade();
    out_color.rgb = msaa_compress(out_color.rgb);
}
#endif
