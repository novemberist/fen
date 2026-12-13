// Ausreißergrenze der Belichtungsmessung (exposure_histogram.frag, adapt_exposure.frag mit
// EXPOSURE_PERCENTILE):
// Histogramm der logarithmischen Helligkeiten des Messrasters, daraus das Mittel der Werte zwischen zwei Anteilen
// der nach Helligkeit geordneten Felder. Die dunkelsten (Ecken, Schatten) und hellsten Felder (Lampen, Funken,
// Mündungsfeuer) bestimmen die Belichtung dann nicht mehr.

// 64 Klassen von je 0,5625 (0,81 EV) über den natürlichen Logarithmus −24..+12: unten unter dem Fuß 1e−10 der
// skalierten Messung (−23,03), oben über dem größten Half-Wert (ln 65504 = 11,09).
const int EXPOSURE_BINS = 64;
const float EXPOSURE_LOG_LOW = -24.0;
const float EXPOSURE_BIN_WIDTH = 0.5625;

int exposure_bin(float value) {
    return clamp(int(floor((value - EXPOSURE_LOG_LOW) / EXPOSURE_BIN_WIDTH)), 0, EXPOSURE_BINS - 1);
}

// Mittel der Werte mit Rang zwischen low·total und high·total (0 ≤ low < high ≤ 1). Von einer Klasse am Rand des
// Fensters zählt nur der Anteil im Fenster, mit dem Mittel dieser Klasse: Die Rechnung kennt die Werte innerhalb
// einer Klasse nicht einzeln. low 0 und high 1 ergeben das Mittel aller Werte.
float exposure_trimmed_mean(float counts[EXPOSURE_BINS], float sums[EXPOSURE_BINS], float total, float low, float high) {
    float first = low * total;
    float last = high * total;
    float seen = 0.0;
    float weight = 0.0;
    float sum = 0.0;
    for (int b = 0; b < EXPOSURE_BINS; b++) {
        float count = counts[b];
        float take = clamp(last - seen, 0.0, count) - clamp(first - seen, 0.0, count);
        if (take > 0.0) {
            sum += sums[b] / count * take;
            weight += take;
        }
        seen += count;
    }
    return weight > 0.0 ? sum / weight : 0.0;
}
