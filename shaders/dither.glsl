// Gerasterte Deckkraft (Mischart dither). Ein Teil mit Schwelle über 1 (DITHER_CUTOFF in models.f90)
// verwirft nach einem festen Raster von vier mal vier Bildpunkten statt nach einer Schwelle: Ein Bildpunkt mit Rang r
// bleibt ab Alpha (r + ½)/16, bei Alpha ½ also genau 8 von 16. Ohne Zeit und ohne Zufall: dieselbe Maske über
// Schritte, Zeichenfolge und MSAA (harter Test, Ausgabedeckung 1). Im Schatten zählt gl_FragCoord im Atlas; die Felder
// beginnen bei Vielfachen von 4 Texeln, das Raster bezieht sich also auf den Ursprung jedes Felds.
// Die Folge ist die des Überblendens der Detailstufen (mesh.frag, in_fade) mit umgekehrter x-Parität in den unteren
// beiden Zeilen: Im Detailband teilen sich beide Stufen dieselbe Materialdeckung, ohne dass eine Stufe sie ganz trägt.
const float DITHER_RANK[16] = float[16](0.5, 8.5, 2.5, 10.5, 12.5, 4.5, 14.5, 6.5,
                                        11.5, 3.5, 9.5, 1.5, 7.5, 15.5, 5.5, 13.5);

bool dither_drops(float alpha) {
    ivec2 pixel = ivec2(gl_FragCoord.xy) & 3;
    return DITHER_RANK[pixel.y * 4 + pixel.x] / 16.0 > alpha;
}
