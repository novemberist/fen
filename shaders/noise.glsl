// Gemeinsame Rauschformeln. Der Block NOISE_CLOUD wird nach dem Lighting-Block eingebunden, nur einmal.

#ifndef NOISE_HASH_DEFINED
#define NOISE_HASH_DEFINED
// Makros halten die Rechnung am Aufrufort, ohne zusätzlichen Funktionsaufruf.
// Bildpunktrauschen für Nebel, Spiegelungen und Tonwertkurve (dort anschließend minus 0,5).
#define noise_pixel_hash(point) fract(52.9829189 * fract(dot(point, vec2(0.06711056, 0.00583715))))
// Drei verschiedene Bewuchs-Hashes: eigene Konstanten für Windphase, Helligkeit und Trockenheit.
#define noise_growth_phase(point) fract(sin(dot(point, vec2(12.9898, 78.233))) * 43758.5453)
#define noise_growth_brightness(point) fract(sin(dot(point, vec2(41.31, 17.77))) * 9631.71)
#define noise_growth_dryness(point) fract(sin(dot(point, vec2(7.13, 93.9))) * 2137.33)
#endif

#ifdef NOISE_CLOUD
// Wolken: eine gedachte Schicht in fester Höhe, deren Dichte aus mehrlagigem Rauschen kommt. Dieselbe Funktion
// gilt für den Himmel (sky.frag), für die Schatten der Wolken am Boden (mesh.frag) und im Dunst (volume.frag).
float noise_cloud_cell(vec2 cell) {
    return fract(sin(dot(cell, vec2(127.1, 311.7))) * 43758.5453);
}

// Wie stark die zufällige Richtung der Gitterecke corner zum Punkt at hin zeigt.
float noise_cloud_slope(vec2 corner, vec2 at) {
    float angle = 6.2831853 * noise_cloud_cell(corner);
    return dot(vec2(cos(angle), sin(angle)), at - corner);
}

// Rauschen von 0 bis 1 aus zufälligen Richtungen an den Gitterecken (nicht aus zufälligen Werten): So zeichnet
// sich das Gitter selbst nicht als Muster aus Kästchen ab.
float noise_cloud_noise(vec2 p) {
    vec2 base = floor(p);
    vec2 f = fract(p);
    vec2 u = f * f * f * (f * (f * 6.0 - 15.0) + 10.0);
    float low = mix(noise_cloud_slope(base, p), noise_cloud_slope(base + vec2(1.0, 0.0), p), u.x);
    float high = mix(noise_cloud_slope(base + vec2(0.0, 1.0), p), noise_cloud_slope(base + vec2(1.0, 1.0), p), u.x);
    return 0.5 + 0.72 * mix(low, high, u.y);
}

// Rauschen in octaves Lagen, jede halb so groß und halb so stark wie die vorige und etwas gedreht; die feinen
// Lagen wandern mit der Zeit gegen die groben, so ändern die Wolken langsam ihre Form.
float noise_cloud_layers(vec2 p, int octaves) {
    const mat2 turn = mat2(0.8, 0.6, -0.6, 0.8);
    float total = 0.0;
    float weight = 0.5;
    for (int i = 0; i < octaves; i++) {
        total += weight * noise_cloud_noise(p + lighting.cloud_drift.z * float(i));
        p = turn * p * 2.03;
        weight *= 0.5;
    }
    return total / (1.0 - weight * 2.0);
}

#endif
