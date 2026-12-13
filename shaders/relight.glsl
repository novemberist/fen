// Gemeinsames der beiden Kerne für das indirekte Licht zur Laufzeit auf der Grafikkarte (relight_rays.comp,
// relight_gather.comp; angesteuert von src/render/light_compute.f90). Die Rechnung ist die von relight_probes in
// src/scene/light_field.f90, und wer dort etwas ändert, ändert es auch hier.

// Muss zu relight_uniforms in light_compute.f90 passen.
layout(set = 2, binding = 0) uniform Relight {
    vec4 sun_direction;     // zum Licht; w: 1 mit Himmel, 0 mit gleichmäßigem Umgebungslicht
    vec4 sun_color;
    vec4 zenith;
    vec4 horizon;
    vec4 ground;
    vec4 ambient;           // w: 1, wenn die Voxel einen ganzen Satz Sonnensicht tragen (sonst Schattenstrahl)
    vec4 probe_origin;      // w: Anteil, um den das Gezeigte je Bild auf den Wert zugleitet
    vec4 probe_spacing;     // w: kleinster Abstand der drei Achsen
    vec4 voxel_origin;      // w: Kantenlänge eines Voxels
    ivec4 probe_counts;     // w: Nummer des Bildes
    ivec4 voxel_counts;     // w: steckende Messpunkte rechnen nur jedes soundsovielte Mal
    ivec4 near_low;         // Quader der nahen Messpunkte: erste Ecke; w: wo die Runde in ihm steht
    ivec4 near_span;        // seine Ausdehnung; w: wie viele ab dort in diesem Bild rechnen
    ivec4 far_turn;         // dasselbe fürs ganze Gitter: x: wo die Runde steht, y: wie viele rechnen
} u;

const int RAYS_PER_SET = 32;
const int RAY_SETS = 4;
const int RAYS = RAYS_PER_SET * RAY_SETS;
const float GOLDEN_ANGLE = 2.39996323;
const float FULL_TURN = 6.2831853;
const float NEVER = 1.0e30;

// Nummer eines Messpunkts im Gitter (ab 0, x am schnellsten).
int probe_number(ivec3 probe) {
    return probe.x + u.probe_counts.x * (probe.y + u.probe_counts.y * probe.z);
}

// Die Messpunkte, die in diesem Bild rechnen, sind zwei zusammenhängende Stücke zweier Runden: einer durch den
// Quader um die Kamera und einer durchs ganze Gitter. Ihre Stelle in dieser Reihe (ab 0) ist zugleich ihr Platz
// im Buffer der Strahlen. Welcher Messpunkt steht an der Stelle entry?
ivec3 probe_at(int entry) {
    if (entry < u.near_span.w) {
        ivec3 span = u.near_span.xyz;
        int index = (u.near_low.w + entry) % (span.x * span.y * span.z);
        return u.near_low.xyz + ivec3(index % span.x, (index / span.x) % span.y, index / (span.x * span.y));
    }
    ivec3 counts = u.probe_counts.xyz;
    int index = (u.far_turn.x + entry - u.near_span.w) % (counts.x * counts.y * counts.z);
    return ivec3(index % counts.x, (index / counts.x) % counts.y, index / (counts.x * counts.y));
}

// Und umgekehrt: die Stelle des Messpunkts in der Reihe, oder -1, wenn er in diesem Bild nicht rechnet.
int entry_of(ivec3 probe) {
    ivec3 local = probe - u.near_low.xyz;
    ivec3 span = u.near_span.xyz;
    if (all(greaterThanEqual(local, ivec3(0))) && all(lessThan(local, span))) {
        int total = span.x * span.y * span.z;
        int offset = (local.x + span.x * (local.y + span.y * local.z) - u.near_low.w + total) % total;
        if (offset < u.near_span.w) return offset;
    }
    int whole = u.probe_counts.x * u.probe_counts.y * u.probe_counts.z;
    int offset = (probe_number(probe) - u.far_turn.x + whole) % whole;
    if (offset < u.far_turn.y) return u.near_span.w + offset;
    return -1;
}

// Ein Messpunkt, der steckt, schickt nur jedes soundsovielte Mal Strahlen los; dazwischen füllt er sich aus seinen
// Nachbarn.
bool sends_rays(ivec3 probe, bool buried) {
    return !buried || (u.probe_counts.w + probe_number(probe)) % u.voxel_counts.w == 0;
}

// Richtung des Strahls ray (ab 0) des Messpunkts mit der Nummer number: RAY_SETS Sätze von je RAYS_PER_SET
// gleichmäßig über die Kugel verteilten Richtungen, jeder Satz anders gedreht (ray_rotation in light_field.f90).
vec3 ray_direction(int number, int ray) {
    int set = ray / RAYS_PER_SET;
    int within = ray % RAYS_PER_SET + 1;
    vec3 angle = FULL_TURN * fract(float(number + 1) * vec3(0.7548777, 0.5698403, 0.4301597)
                                   + float(set) * vec3(0.3819660, 0.6180340, 0.2360680));
    vec3 c = cos(angle);
    vec3 s = sin(angle);
    mat3 rotation = mat3(vec3(c.y * c.z, c.y * s.z, -s.y),
                         vec3(s.x * s.y * c.z - c.x * s.z, s.x * s.y * s.z + c.x * c.z, s.x * c.y),
                         vec3(c.x * s.y * c.z + s.x * s.z, c.x * s.y * s.z - s.x * c.z, c.x * c.y));
    float height = 1.0 - 2.0 * (float(within) - 0.5) / float(RAYS_PER_SET);
    float radius = sqrt(max(1.0 - height * height, 0.0));
    float around = GOLDEN_ANGLE * float(within);
    return rotation * vec3(radius * cos(around), height, radius * sin(around));
}
