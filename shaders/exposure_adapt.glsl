// Logarithmische Helligkeit mit getrennten Zeitkonstanten. History liegt in RGBA32F, nicht Half.
float exposure_adapt(float previous, float measured, float seconds, float bright, float dark, bool valid) {
    if (!valid) return measured;
    if (seconds <= 0.0) return previous;
    float tau = measured > previous ? bright : dark;
    if (tau <= 0.0) return measured;
    float fraction = 1.0 - exp(-seconds / tau);
    return previous + (measured - previous) * fraction;
}
