// Diffusmodelle des direkten Lichts (Sonne, Lampen); eingebunden von mesh.frag und decals.frag.
// Nummern, Quellen und dieselbe Rechnung in doppelter Genauigkeit: src/core/diffuse_models.f90 (Orakel des
// Modultests diffuse_models_check). Ergebnis in den Lichteinheiten der Engine: π mal BRDF, Lambert ist rho; ohne n·l.
// roughness ist die perzeptive Rauheit, α = roughness².
const int DIFFUSE_LAMBERT = 0;
const int DIFFUSE_BURLEY = 1;
const int DIFFUSE_BURLEY_RENORMALIZED = 2;
const int DIFFUSE_OREN_NAYAR = 3;
const int DIFFUSE_CHAN = 4;
const int DIFFUSE_HAMMON = 5;
// Kein BRDF, sondern das ganze Lichtmodell der festen Pipeline (Direct3D 7/8): mesh.frag und decals.frag rechnen
// dafür in Bildschirmwerten in eigenen Zweigen, diffuse_reflectance liefert nur die Grundfarbe.
const int DIFFUSE_FIXED = 6;

// Bildschirmwerte der festen Pipeline (mesh.frag, decals.frag): die sRGB-Kurve, wie die Hardware sie beim Lesen
// der Texturen und Schreiben des Ziels benutzt.
vec3 fixed_srgb_encode(vec3 value) {
    value = clamp(value, vec3(0.0), vec3(1.0));
    return mix(12.92 * value, 1.055 * pow(value, vec3(1.0 / 2.4)) - 0.055, step(vec3(0.0031308), value));
}

// Umgekehrt, oben nicht begrenzt: Die Summe der Lichter reicht bis 2 (doppelte Textur).
vec3 fixed_srgb_decode(vec3 value) {
    value = max(value, vec3(0.0));
    return mix(value / 12.92, pow((value + 0.055) / 1.055, vec3(2.4)), step(vec3(0.04045), value));
}

// (1 − μ)⁵ ohne pow: pow ist für negative Grundwerte nicht festgelegt, und μ kann durch Rundung über 1 liegen.
float diffuse_fifth(float mu) {
    float m = 1.0 - mu;
    float m2 = m * m;
    return m2 * m2 * m;
}

float diffuse_schlick(float f90, float mu) {
    return 1.0 + (f90 - 1.0) * diffuse_fifth(mu);
}

// Richtungsalbedo der Einzelstreuung von Fujiis Oren-Nayar (Polynom aus EON, Fehler unter 0,1 %).
float diffuse_fon_albedo(float mu, float r) {
    float m = 1.0 - mu;
    float g = m * (0.0571085289 + m * (0.491881867 + m * (-0.332181442 + m * 0.0714429953)));
    return (1.0 + r * g) / (1.0 + (0.5 - 2.0 / (3.0 * 3.14159265)) * r);
}

// n_dot_l > 0 vorausgesetzt; n_dot_v ist schon auf 1e-4 gehoben, l_dot_h und n_dot_h nicht negativ.
vec3 diffuse_reflectance(int model, vec3 rho, float n_dot_l, float n_dot_v, float l_dot_v, float l_dot_h,
                         float n_dot_h, float roughness) {
    float r = clamp(roughness, 0.0, 1.0);
    float alpha = r * r;
    if (model == DIFFUSE_BURLEY) {
        float f90 = 0.5 + 2.0 * r * l_dot_h * l_dot_h;
        return rho * (diffuse_schlick(f90, n_dot_l) * diffuse_schlick(f90, n_dot_v));
    }
    if (model == DIFFUSE_BURLEY_RENORMALIZED) {
        float f90 = 0.5 * r + 2.0 * r * l_dot_h * l_dot_h;
        return rho * (diffuse_schlick(f90, n_dot_l) * diffuse_schlick(f90, n_dot_v) * mix(1.0, 1.0 / 1.51, r));
    }
    if (model == DIFFUSE_OREN_NAYAR) {
        float s = l_dot_v - n_dot_l * n_dot_v;
        float over_t = s > 0.0 ? s / max(n_dot_l, n_dot_v) : s;
        float a = 1.0 / (1.0 + (0.5 - 2.0 / (3.0 * 3.14159265)) * r);
        float average = a * (1.0 + (2.0 / 3.0 - 28.0 / (15.0 * 3.14159265)) * r);
        // Für Licht und Blick über der Fläche ist s/t >= -1; ein Blick von unten (Normalenkarten) bleibt bei null.
        vec3 single = rho * (a * max(1.0 + r * over_t, 0.0));
        // Der Nenner bleibt positiv auch für Albedo über 1 (Eckpunktfarben mal Textur dürfen das).
        vec3 rho_ms = rho * rho * average / max(vec3(1e-4), vec3(1.0) - rho * (1.0 - average));
        float spread = max(1e-7, 1.0 - diffuse_fon_albedo(n_dot_v, r)) * max(1e-7, 1.0 - diffuse_fon_albedo(n_dot_l, r))
                       / max(1e-7, 1.0 - average);
        return single + rho_ms * spread;
    }
    if (model == DIFFUSE_CHAN) {
        // Glanz g aus α nach Chans Gleichung 2 umgekehrt: α = sqrt(2 / (1 + 2^(18 g))).
        float gloss = clamp(log2(max(2.0 / max(alpha * alpha, 1e-12) - 1.0, 1.0)) / 18.0, 0.0, 1.0);
        float rough = l_dot_h + diffuse_fifth(l_dot_h);
        float smooth_part = (1.0 - 0.75 * diffuse_fifth(n_dot_l)) * (1.0 - 0.75 * diffuse_fifth(n_dot_v));
        float fd = mix(rough, smooth_part, clamp(2.2 * gloss - 0.5, 0.0, 1.0));
        float bump = (34.5 * gloss * gloss - 59.0 * gloss + 24.5) * exp2(-max(73.2 * gloss - 21.2, 8.9) * sqrt(n_dot_h))
                     * l_dot_h;
        return rho * (fd + bump);
    }
    if (model == DIFFUSE_HAMMON) {
        float facing = 0.5 + 0.5 * l_dot_v;
        float rough = facing * (0.9 - 0.4 * facing) * ((0.5 + n_dot_h) / max(n_dot_h, 1e-4));
        float smooth_part = 1.05 * (1.0 - diffuse_fifth(n_dot_l)) * (1.0 - diffuse_fifth(n_dot_v));
        return rho * (mix(smooth_part, rough, alpha) + rho * (0.1159 * 3.14159265 * alpha));
    }
    return rho;
}
