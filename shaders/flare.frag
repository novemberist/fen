#version 450

// Gezielte Flares: Form eines Elements im eigenen Quadrat −1..1. Dieselbe Rechnung steht in
// flare_shape (src/render/flares.f90), deren Fläche die Helligkeit normiert; beide ändern sich zusammen.
layout(location = 0) in vec2 in_local;
layout(location = 1) flat in vec4 in_color;
layout(location = 0) out vec4 out_color;

// Größter Beitrag eines Elements je Bildpunkt (FLARE_ELEMENT_CAP): 256 Elemente bleiben so im Halbzahlformat.
const float CAP = 200.0;

// Richtungen der Sternachsen k·π/n für n = 2, 3, 4 (Plätze 0..1, 2..4, 5..8).
const vec2 AXES[9] = vec2[9](vec2(1.0, 0.0), vec2(0.0, 1.0),
                            vec2(1.0, 0.0), vec2(0.5, 0.8660254), vec2(-0.5, 0.8660254),
                            vec2(1.0, 0.0), vec2(0.70710678, 0.70710678), vec2(0.0, 1.0), vec2(-0.70710678, 0.70710678));

float shape(int kind, vec2 p) {
    float r = length(p);
    if (r >= 1.0) return 0.0;
    if (kind == 0) return 1.0 - smoothstep(0.7, 1.0, r);
    if (kind == 1) {
        float t = (r - 0.8) / 0.08;
        return exp(-t * t) * (1.0 - smoothstep(0.9, 1.0, r));
    }
    // Stern mit zwei, drei oder vier Achsen: dünne Strahlen, die zur Spitze hin auslaufen, und ein weiches Zentrum.
    int axes = kind;
    int first = kind == 2 ? 0 : (kind == 3 ? 2 : 5);
    float c = r / 0.08;
    float value = 0.6 * exp(-c * c);
    for (int k = 0; k < axes; k++) {
        vec2 a = AXES[first + k];
        float along = abs(dot(p, a));
        float across = abs(p.y * a.x - p.x * a.y) / 0.025;
        value += (1.0 - along) * (1.0 - along) * exp(-across * across);
    }
    return value;
}

void main() {
    // Ringe und Sterne: vier Proben im gedrehten Raster über den Bildpunkt; dünne Linien zerfallen sonst in Punkte,
    // wenn das Optikziel klein ist (halbe Szene, kleines Fenster). Im Mittel bleibt die Energie dieselbe. Das weiche
    // Scheibchen braucht das nicht.
    int kind = int(in_color.a + 0.5);
    vec2 dx = dFdx(in_local), dy = dFdy(in_local);
    float covered = shape(kind, in_local);
    if (kind > 0) {
        covered = 0.25 * (shape(kind, in_local + 0.375 * dx + 0.125 * dy) + shape(kind, in_local - 0.375 * dx - 0.125 * dy)
                        + shape(kind, in_local + 0.125 * dx - 0.375 * dy) + shape(kind, in_local - 0.125 * dx + 0.375 * dy));
    }
    out_color = vec4(min(in_color.rgb * covered, vec3(CAP)), 1.0);
}
