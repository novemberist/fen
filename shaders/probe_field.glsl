// Abfrage der Messpunkte mit Tiefenfeld. Eingebunden von mesh.frag mit -DPROBE_FIELD und von reflection_probe.glsl mit
// -DPROBES; beide nennen die Bindung FIELD_ATLAS_BINDING. Statt trilinear aus der Textur zu lesen, gewichtet sie die
// acht Nachbarn einzeln: Rückseite, Chebyshev über das Tiefenfeld, steckende Messpunkte zählen nicht. Die Gewichte
// werden normiert: Licht geht nur verloren, wenn alle hellen Nachbarn tatsächlich verdeckt sind. Sieht kein Nachbar die
// Stelle, gilt das gewöhnliche trilineare Licht: nie schwarz, nur weil die Abfrage nichts weiß. Atlas: eine eigene
// Textur R16G16F, je Messpunkt eine Kachel FIELD_TILE × FIELD_TILE mit einem Texel Rand. Die Kachel der laufenden
// Nummer i = x + nx·(y + ny·z) liegt in Spalte i % FIELD_COLUMNS, Zeile (i / FIELD_COLUMNS) % FIELD_ROWS und Schicht i
// / (FIELD_COLUMNS · FIELD_ROWS); so passt jedes Gitter, gleich wie lang eine Achse ist. Das Feld ist ein Ring: Sein
// Platz ist der Weltindex modulo der Maße, nicht der Platz im Fenster. Der Versatz des Rings steht in
// lighting.probe_ring (Platz von Fensterindex 1 je Achse); ein Rücken kopiert darum nichts, und nur neue oder neu
// gerechnete Kacheln gehen an die Karte. r Mittel, g Wurzel des Mittels des Quadrats, „steckt“ als negativer Wert von r
// (steckende Messpunkte bekommen den Betrag 1, damit das Kennzeichen nicht am Vorzeichen der Null hängt). Die
// Kachelseite kommt aus build.sh (-DDEPTH_SIDE, -DFIELD_ATLAS_SIDE), die eine Quelle ist DEPTH_SIDE in
// src/scene/probe_depth.f90. Gelesen wird ohne Sampler (die größten Fassungen brauchen alle 16 Sampler je Stufe):
// deshalb bilinear von Hand aus vier texelFetch statt eines textureLod. Das Ergebnis ist dasselbe wie das der
// Filtereinheit, nur führen ihre 8-Bit-Gewichte die Zwischenwerte nicht mit; die Werte sind ohnehin auf ein Byte je
// Richtung abgelegt.
#ifndef DEPTH_SIDE
#error "DEPTH_SIDE fehlt: build.sh gibt es als -D an (src/scene/probe_depth.f90)."
#endif
#ifndef FIELD_ATLAS_SIDE
#error "FIELD_ATLAS_SIDE fehlt: build.sh gibt es als -D an (src/render/light_probes.f90)."
#endif
#ifndef FIELD_ATLAS_BINDING
#error "FIELD_ATLAS_BINDING fehlt: der einbindende Shader nennt den Platz hinter den Samplern."
#endif

layout(set = 2, binding = FIELD_ATLAS_BINDING) uniform texture3D field_atlas;

const int FIELD_INNER_SIDE = DEPTH_SIDE;
const int FIELD_TILE = DEPTH_SIDE + 2;
const float FIELD_INNER = float(DEPTH_SIDE);
const int FIELD_COLUMNS = FIELD_ATLAS_SIDE / FIELD_TILE;
const int FIELD_ROWS = FIELD_COLUMNS;
// Der Prüfpunkt rückt von der Fläche ab, in Abständen des Gitters: längs der Normale der Fläche und zur Kamera. Der Anteil zur
// Kamera trennt dünne Wände.
const float FIELD_NORMAL_BIAS = 0.3;
const float FIELD_VIEW_BIAS = 0.25;
// So viel behält ein Messpunkt hinter der Fläche. Größer und linear statt quadratisch gegen zu dunkle Stellen an
// Wänden und in Ecken.
const float FIELD_BACK_FLOOR = 0.3;
// Kleinste Sichtbarkeit nach Chebyshev: Ein verdeckter Messpunkt verschwindet nie ganz.
const float FIELD_LEAST_SEEN = 0.05;
// Unter diesem Gewicht fällt es kubisch; oberhalb bleibt es unverändert.
const float FIELD_CRUSH = 0.2;
// Summe der Gewichte, ab der das Ergebnis ganz gilt; darunter geht es weich ins trilineare Licht über.
const float FIELD_TRUST = 0.02;

// Das Feld des Messpunkts probe (ab 0, Platz im Fenster) in Richtung d als (Mittel, Wurzel des Quadratmittels, frei):
// frei ist 0, wo der Messpunkt steckt. d muss nicht Länge 1 haben; counts sind die Messpunkte je Achse. Die Kachel
// liegt im Ring, nicht am Platz des Fensters.
vec3 field_read(ivec3 probe, vec3 d, vec3 counts) {
    float extent = abs(d.x) + abs(d.y) + abs(d.z);
    vec3 folded = d / (extent > 0.0 ? extent : 1.0);
    vec2 ab = folded.y >= 0.0 ? folded.xz
        : (1.0 - abs(folded.zx)) * vec2(folded.x >= 0.0 ? 1.0 : -1.0, folded.z >= 0.0 ? 1.0 : -1.0);
    // Ab Texelrand gezählt: Mitte des ersten inneren Texels bei 1,5.
    vec2 inner = 1.0 + (ab * 0.5 + 0.5) * FIELD_INNER;
    ivec3 n = ivec3(counts);
    // probe und der Ringversatz sind nicht negativ; der Rest ist darum nicht negativ.
    ivec3 ring = (probe + lighting.probe_ring.xyz) % n;
    int i = ring.x + n.x * (ring.y + n.y * ring.z);
    int column = i % FIELD_COLUMNS;
    int row = (i / FIELD_COLUMNS) % FIELD_ROWS;
    int layer = i / (FIELD_COLUMNS * FIELD_ROWS);
    vec2 base = floor(inner - 0.5);
    vec2 frac = inner - 0.5 - base;
    ivec3 at = ivec3(column * FIELD_TILE + int(base.x), row * FIELD_TILE + int(base.y), layer);
    vec4 t00 = texelFetch(field_atlas, at, 0);
    vec4 t10 = texelFetch(field_atlas, at + ivec3(1, 0, 0), 0);
    vec4 t01 = texelFetch(field_atlas, at + ivec3(0, 1, 0), 0);
    vec4 t11 = texelFetch(field_atlas, at + ivec3(1, 1, 0), 0);
    // „steckt“ ist ein negativer Wert des Mittels (Feldcode: Betrag 1); der Betrag gilt sonst als Abstand. Die vier Texel
    // liegen in derselben Kachel, also trägt sie dasselbe Kennzeichen: eines genügt, das Mischen von „frei“ wäre unnötig.
    vec2 top = mix(vec2(abs(t00.r), t00.g), vec2(abs(t10.r), t10.g), frac.x);
    vec2 bottom = mix(vec2(abs(t01.r), t01.g), vec2(abs(t11.r), t11.g), frac.x);
    return vec3(mix(top, bottom, frac.y), t00.r < 0.0 ? 0.0 : 1.0);
}

// Wie probe_light, mit dem Tiefenfeld; surface ist die Normale der Fläche ohne Normalenkarte: Der Prüfpunkt soll nicht mit
// den Feinheiten der Karte wandern.
vec3 probe_field_light(vec3 position, vec3 n, vec3 surface, vec3 v, out float inside) {
    vec3 counts = lighting.probe_counts.xyz;
    vec3 spacing = lighting.probe_spacing.xyz;
    float least = min(spacing.x, min(spacing.y, spacing.z));
    vec3 lifted = position + (surface * FIELD_NORMAL_BIAS + v * FIELD_VIEW_BIAS) * least;
    vec3 cell = (position + n * lighting.probe_spacing.w - lighting.probe_origin.xyz) / spacing;
    vec3 beyond = max(max(-cell, cell - (counts - 1.0)), 0.0);
    inside = 1.0 - clamp(max(beyond.x, max(beyond.y, beyond.z)), 0.0, 1.0);
    vec3 clamped = clamp(cell, vec3(0.0), counts - 1.0);
    ivec3 last = ivec3(counts) - 1;
    ivec3 base = min(ivec3(floor(clamped)), max(last - 1, ivec3(0)));
    vec3 part = clamped - vec3(base);
    vec3 weight = n * n;
    ivec3 block = ivec3(0, 2, 4) + ivec3(lessThan(n, vec3(0.0)));
    block *= ivec3(counts.x);
    vec3 total = vec3(0.0), plain = vec3(0.0);
    float weights = 0.0;
    for (int corner = 0; corner < 8; corner++) {
        ivec3 step_to = ivec3(corner & 1, (corner >> 1) & 1, (corner >> 2) & 1);
        vec3 share = mix(1.0 - part, part, vec3(step_to));
        float tri = share.x * share.y * share.z;
        if (tri <= 0.0) continue;
        ivec3 probe = min(base + step_to, last);
        vec3 light = weight.x * texelFetch(probes, ivec3(probe.x + block.x, probe.yz), 0).rgb
                   + weight.y * texelFetch(probes, ivec3(probe.x + block.y, probe.yz), 0).rgb
                   + weight.z * texelFetch(probes, ivec3(probe.x + block.z, probe.yz), 0).rgb;
        plain += tri * light;
        vec3 toward = lighting.probe_origin.xyz + vec3(probe) * spacing - lifted;
        float away = max(length(toward), 1e-4);
        vec3 stored = field_read(probe, -toward, counts);
        if (stored.b < 0.5) continue;
        float seen = 0.5 * dot(toward / away, surface) + 0.5 + FIELD_BACK_FLOOR;
        if (away > stored.r) {
            // g ist die Wurzel des Quadratmittels: Erst das Quadrat gibt die Streuung. Das Absolutnehmen hält sie auch
            // nach der Rundung der halben Genauigkeit nicht negativ.
            float spread = abs(stored.g * stored.g - stored.r * stored.r);
            float gap = away - stored.r;
            float chance = spread / max(spread + gap * gap, 1e-6);
            seen *= max(chance * chance * chance, FIELD_LEAST_SEEN);
        }
        if (seen < FIELD_CRUSH) seen *= seen * seen / (FIELD_CRUSH * FIELD_CRUSH);
        weights += tri * seen;
        total += tri * seen * light;
    }
    vec3 result = weights > 1e-5 ? total / weights : plain;
    result = mix(plain, result, clamp(weights / FIELD_TRUST, 0.0, 1.0));
    if (lighting.probe_origin.w > 1.0) result /= lighting.probe_origin.w;
    return result;
}
