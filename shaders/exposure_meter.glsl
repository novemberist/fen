// Gemeinsame Ausdrücke der Belichtungsautomatik (adapt_exposure.frag, tonemap.frag, tonemap_color.glsl). Makros statt
// Funktionen: Jeder Shader übersetzt denselben Ausdruck an seiner Stelle.

// Summe des Lograsters aus meter.frag (64 × 64 Felder) in sum: 32 × 32 bilineare Proben, jede genau auf der Ecke
// zwischen zwei mal zwei Feldern, also deren Mittel; geteilt durch EXPOSURE_RASTER_COUNT ist es das Mittel des Bildes.
#define EXPOSURE_RASTER_COUNT 1024.0
#define EXPOSURE_RASTER_SUM(raster, sum) \
    for (int x = 0; x < 32; x++) { \
        for (int y = 0; y < 32; y++) sum += texture(raster, (vec2(x, y) + 0.5) / 32.0).r; \
    }

// Automatikfaktor aus dem gemerkten Logmittel: Die mittlere Helligkeit der Szene soll auf einem dunklen Grau landen
// (0,09: halb so hell wie das übliche mittlere Grau, sonst brennt in Szenen mit viel Schatten alles Besonnte aus),
// begrenzt auf den kleinsten (y) und größten (z) Faktor; die Belichtung aus dem Skript wirkt dann als Korrektur
// obendrauf.
#define EXPOSURE_FACTOR(adapted, limits) clamp(0.09 / exp(texture(adapted, vec2(0.5)).r), (limits).y, (limits).z)
