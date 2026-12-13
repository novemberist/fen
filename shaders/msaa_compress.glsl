// Kompression heller Werte vor dem Auflösen der Mehrfachabtastung. Eingebunden nach lighting.glsl: Das Gewicht e steht
// in lighting.fog_range.z, 0 heißt aus (ohne Mehrfachabtastung und in der Nebenansicht).
//
// Das Auflösen mittelt die Abtastungen eines Bildpunkts linear. Neben einer Lampe (50) liegt das Mittel einer halb
// gedeckten Kante dann weit über Weiß, und die Tonwertkurve zeigt die Kante fast so hell wie die Lampe: Die Treppe kehrt
// an hellen Kanten zurück. Deshalb schreiben Himmel und Deckendes ihre Farbe gestaucht: x = e·m mit m dem größten Kanal
// (schützt gesättigte Farben) und e der Belichtung vom gespeicherten Wert bis vor die Tonwertkurve (manuelle Belichtung
// mal 2^EV), dann c' = c · f(x)/x. f ist die Schulter der neutralen Tonwertkurve (der Vorgabe, tonemap.frag): bis
// 0,76 unverändert, darüber 1 − 0,24²/(x − 0,52). So mittelt das Auflösen in dem Raum, den die Tonwertkurve zeigt;
// msaa_settle.frag (-DMSAA_COMPRESSED) entpackt danach, die Leser danach bekommen gespeicherte Werte wie ohne
// Kompression. Was nicht heller als 0,76 ist, bleibt Bit für Bit, wie es ist.
//
// Ab x = 4 geht f als Gerade mit der Steigung am Knick weiter: Die Schulter allein ließe für sehr Helles (Lampen,
// Sonnenscheibe) im Halbzahlformat keine Genauigkeit. Der Fehler nach dem Entpacken ist die Rundung der Halbzahl mal
// f/(x·f'), am Knick 52, also höchstens etwa 1,3 %, darüber und darunter weniger.
const float MSAA_TOE = 0.76;
const float MSAA_SHOULDER = 0.24;
const float MSAA_KNEE = 4.0;

float msaa_brightest(vec3 color) {
    return max(max(color.r, color.g), max(color.b, 0.0));
}

// f(x) für x > MSAA_TOE.
float msaa_squeeze(float x) {
    float shoulder2 = MSAA_SHOULDER * MSAA_SHOULDER;
    float lift = MSAA_SHOULDER - MSAA_TOE;
    if (x <= MSAA_KNEE) return 1.0 - shoulder2 / (x + lift);
    float rise = shoulder2 / ((MSAA_KNEE + lift) * (MSAA_KNEE + lift));
    return 1.0 - shoulder2 / (MSAA_KNEE + lift) + rise * (x - MSAA_KNEE);
}

// Umkehrung von f für t > MSAA_TOE.
float msaa_unsqueeze(float t) {
    float shoulder2 = MSAA_SHOULDER * MSAA_SHOULDER;
    float lift = MSAA_SHOULDER - MSAA_TOE;
    float bend = 1.0 - shoulder2 / (MSAA_KNEE + lift);
    if (t <= bend) return shoulder2 / (1.0 - t) - lift;
    float rise = shoulder2 / ((MSAA_KNEE + lift) * (MSAA_KNEE + lift));
    return MSAA_KNEE + (t - bend) / rise;
}

vec3 msaa_compress(vec3 stored) {
    float weight = lighting.fog_range.z;
    float x = weight * msaa_brightest(stored);
    if (weight <= 0.0 || x <= MSAA_TOE) return stored;
    return stored * (msaa_squeeze(x) / x);
}

vec3 msaa_expand(vec3 packed) {
    float weight = lighting.fog_range.z;
    float t = weight * msaa_brightest(packed);
    if (weight <= 0.0 || t <= MSAA_TOE) return packed;
    return packed * (msaa_unsqueeze(t) / t);
}
