// Deckung eines Zeichens einer SDF-Schrift, gemeinsam für ui.frag (FLAG_SDF) und world_text.frag. Die Seite trägt je
// Texel ein Byte b des Abstandsfelds im roten Kanal: Abstand zur Kante in Texeln (b/255 - 0,5) * 2R, innen positiv,
// außerhalb der Reichweite R auf -R geklemmt (die freie Seite ist 0, also ganz außen).
//
// - Kantenbreite über Ableitungen: Texel je Bildpunkt (rate) ist der größere der beiden Achsmaßstäbe der
//   Atlaskoordinate; Abstand in Bildpunkten = Abstand in Texeln / rate, Deckung clamp(Abstand + 0,5, 0, 1), eine
//   Rampe über genau einen Bildpunkt (kein smoothstep, der die Kante schmaler und bei Bewegung unruhiger macht).
// - Gewicht: weight verschiebt die Schwelle um so viele Texel (positiv fetter).
// - Verkleinern: Ab SDF_QUAD_FROM Texeln je Bildpunkt kommen vier Abtastungen im gedrehten Raster mit halb so
//   breiter Rampe je Abtastung dazu, ab SDF_QUAD_FULL zählen nur sie (dazwischen gemischt, damit beim stetigen
//   Verkleinern keine Stufe springt). Eine Abtastung, die ganz außen liegt (am Rand der Reichweite), deckt nichts:
//   Bei starker Verkleinerung reicht -R in Bildpunkten nicht mehr für die halbe Rampe, und der Hintergrund bekäme
//   sonst Deckung.
// - Ausblenden: Liegen mehr als 4R Texel auf einem Bildpunkt (unter S/(4R) Bildpunkten je Geviert), blendet die
//   Deckung linear aus, bis 8R null. So bleibt Text ohne zeitliche Glättung ruhig.
// Ohne zeitliche Glättung, ohne Zufall: Dasselbe Bild ergibt dieselbe Deckung.

const float SDF_QUAD_FROM = 1.0;
const float SDF_QUAD_FULL = 2.0;

// Abstand in Texeln an der Stelle texel (Texelkoordinaten der Seite); outside: ganz außen.
float sdf_distance(sampler2D atlas, vec2 texel, vec2 size, float range, out bool outside) {
    float b = textureLod(atlas, texel / size, 0.0).r;
    float d = (b - 0.5) * 2.0 * range;
    outside = d <= 0.02 - range;
    return d;
}

float sdf_coverage(sampler2D atlas, vec2 uv, vec2 uv_dx, vec2 uv_dy, float range, float weight) {
    vec2 size = vec2(textureSize(atlas, 0));
    vec2 texel = uv * size;
    vec2 dx = uv_dx * size;
    vec2 dy = uv_dy * size;
    float rate = max(max(length(dx), length(dy)), 1.0e-6);
    float fade = clamp(8.0 * range / rate - 1.0, 0.0, 1.0);
    if (fade <= 0.0) return 0.0;
    bool outside;
    float d = sdf_distance(atlas, texel, size, range, outside);
    float single = outside ? 0.0 : clamp((d + weight) / rate + 0.5, 0.0, 1.0);
    float quad_share = clamp((rate - SDF_QUAD_FROM) / (SDF_QUAD_FULL - SDF_QUAD_FROM), 0.0, 1.0);
    if (quad_share <= 0.0) return single * fade;
    // Gedrehtes Raster: vier Punkte je Bildpunkt, Versatz in Bildpunkten entlang der beiden Achsen des Bildes.
    const vec2 OFFSETS[4] = vec2[](vec2(0.125, 0.375), vec2(0.375, -0.125), vec2(-0.125, -0.375),
                                   vec2(-0.375, 0.125));
    float quad = 0.0;
    for (int i = 0; i < 4; ++i) {
        float di = sdf_distance(atlas, texel + OFFSETS[i].x * dx + OFFSETS[i].y * dy, size, range, outside);
        quad += outside ? 0.0 : clamp(2.0 * (di + weight) / rate + 0.5, 0.0, 1.0);
    }
    return mix(single, 0.25 * quad, quad_share) * fade;
}

// Deckung eines Texteffekts aus dem Feld. d ist der Abstand in Texeln (positiv innen), rate die Texel je Bildpunkt,
// weight das Gewicht in Texeln. soft > 0: Schatten, Rampe über soft Texel (mindestens ein Bildpunkt); glow > 0:
// Leuchten, das nach außen (d negativ) über glow Texel quadratisch abfällt und innen voll deckt.
float sdf_effect_shape(float d, float rate, float weight, float soft, float glow) {
    if (glow > 0.0) {
        float t = clamp(-(d + weight) / glow, 0.0, 1.0);
        return (1.0 - t) * (1.0 - t);
    }
    float width = max(soft / rate, 1.0);
    return clamp((d + weight) / rate / width + 0.5, 0.0, 1.0);
}

// Wie sdf_coverage, aber für einen Effekt: dieselben vier Abtastungen und dasselbe Ausblenden, nur mit der Kurve von
// sdf_effect_shape. Außerhalb der Reichweite (Rand des Felds) deckt auch ein Effekt nichts.
float sdf_effect_coverage(sampler2D atlas, vec2 uv, vec2 uv_dx, vec2 uv_dy, float range, float weight,
                          float soft, float glow) {
    vec2 size = vec2(textureSize(atlas, 0));
    vec2 texel = uv * size;
    vec2 dx = uv_dx * size;
    vec2 dy = uv_dy * size;
    float rate = max(max(length(dx), length(dy)), 1.0e-6);
    float fade = clamp(8.0 * range / rate - 1.0, 0.0, 1.0);
    if (fade <= 0.0) return 0.0;
    bool outside;
    float d = sdf_distance(atlas, texel, size, range, outside);
    float single = outside ? 0.0 : sdf_effect_shape(d, rate, weight, soft, glow);
    float quad_share = clamp((rate - SDF_QUAD_FROM) / (SDF_QUAD_FULL - SDF_QUAD_FROM), 0.0, 1.0);
    if (quad_share <= 0.0) return single * fade;
    const vec2 OFFSETS[4] = vec2[](vec2(0.125, 0.375), vec2(0.375, -0.125), vec2(-0.125, -0.375),
                                   vec2(-0.375, 0.125));
    float quad = 0.0;
    for (int i = 0; i < 4; ++i) {
        float di = sdf_distance(atlas, texel + OFFSETS[i].x * dx + OFFSETS[i].y * dy, size, range, outside);
        quad += outside ? 0.0 : sdf_effect_shape(di, rate, weight, soft, glow);
    }
    return mix(single, 0.25 * quad, quad_share) * fade;
}
