// Prozedurales live im Materialprogramm: die Farbrampe (Operation 59, ramp), das Rauschen (Operation 58, noise: Wert
// und Perlin, 2D und 3D) und Worley (F1, F2, Differenz in 2D und 3D, Kante in 2D); ergebnisgleich gespart wird durch
// Umbrechen einmal je Achse, Worley-Zellen nur mit Schranke unter dem bisher nächsten Abstand und Blende vor dem
// Gitter. Eingebunden von uv_program.glsl nur mit UV_PROCEDURAL: in den Interpreter-Fassungen *_uvprog (Stufe 2, SpecId
// 0 = 2, nur Rückfall), der spezialisierten Familie *_uvspecproc und dem Prüfkern der Materialprogramme. Die Fassungen
// *_uvspec und *_uvlit und decals.frag tragen den Code nicht (dort scheitert die Operation).
//
// Rechnung wie uv_ramp32 in src/assets/uv_programs.f90 und uv_noise32 in src/assets/uv_procedural.f90, Schritt für
// Schritt: nur +, −, ·, Vergleiche, floor, Kanalwahl, Bit- und Ganzzahlrechnung, alle Zwischenwerte precise (kein
// FMA). Der Flush entfällt bei S (Summe mit 0 oder |Operand| ≥ 2⁻¹⁰²) und P (Produkt mit 0 oder |Faktor| ≥ 1).
// Die markierten Schritte entsprechen kept32 im Orakel. Der Shader teilt nie (Kehrwerte, HSV-Punkte und
// fl(1/total) schreibt die Engine beim Anlegen), Wurzel und Winkel sind feste Folgen. So ist das Ergebnis Bit für Bit
// das des Orakels, auf jedem Treiber, der +, −, · korrekt rundet.
//
// Für noise stellt der Einbinder bereit: vec3 uv_program_slope(vec4 a) (größter Betrag der Ableitungen von a.xyz nach
// x und y des Bildschirms, im einheitlichen Ablauf gerufen), oder mit UV_PROGRAM_GIVEN_FOOTPRINT die feste Größe des
// Bildpunkts float uv_program_given_footprint() (Prüfkern, wie das Orakel).

// Lage i (0..7) der Rampe ab dem Vierer at.
float uv_procedural_lag(uint first, uint at, uint i) {
    return uv_program_constant(first, at + (i >> 2u))[i & 3u];
}

// Rampe an t = saturate(x) mit Angabe p (Bits 0–16 Verweis, 17–20 Punktzahl 2..8, 21–22 Übergang, 23 HSV): Abschnitt
// mit p_{i−1} < t ≤ p_i; l = t − p_{i−1}; linear und weich s = min(l · k_i, 1), am rechten Stützpunkt genau 1, weich danach (s·s)·(3 − 2s);
// konstant s = 1 genau dann, wenn l ≥ p_i − p_{i−1}. RGB c_{i−1}·(1 − s) + c_i·s, HSV über die Punkte (h, s, v) der
// Engine mit Farbton auf dem kürzeren Weg (wie ramp_color im Rezeptkern). Ergebnis (r, g, b, 1).
vec4 uv_procedural_ramp(float x, uint p, uint first) {
    uint at = p & 131071u;
    uint points = (p >> 17u) & 15u;
    uint blend = (p >> 21u) & 3u;
    bool hsv = ((p >> 23u) & 1u) != 0u;
    uint inverses = at + (points + 3u) / 4u;
    uint colors = inverses + (points + 2u) / 4u;
    precise float t = uv_program_normal(x < 0.0 ? 0.0 : (1.0 < x ? 1.0 : x));
    uint segment = 1u;
    for (uint i = 1u; i + 1u < points; i++) {
        if (t > uv_procedural_lag(first, at, i)) segment = i + 1u;
    }
    float left = uv_procedural_lag(first, at, segment - 1u);
    float right = uv_procedural_lag(first, at, segment);
    float inverse = uv_program_constant(first, inverses + ((segment - 1u) >> 2u))[(segment - 1u) & 3u];
    precise float l = uv_program_normal(t - left);
    precise float s, q, w;
    precise float gap = right - left;
    gap = uv_program_normal(gap);
    if (blend == 1u) {
        s = l >= gap ? 1.0 : 0.0;
    } else {
        s = l * inverse;
        s = uv_program_normal(s);
        s = 1.0 < s ? 1.0 : s;
        // Am rechten Stützpunkt (t = p_i) genau 1 (l · k_i kann dort 1 − 2^-24 sein). t selbst, nicht l gegen die
        // Lücke: deren Rundung träfe auch den Float32-Wert davor.
        s = t >= right ? 1.0 : s;
        if (blend == 2u) {
            q = s * s;
            q = uv_program_normal(q);
            w = 2.0 * s;
            w = uv_program_normal(w);
            w = 3.0 - w;
            w = uv_program_normal(w);
            s = q * w;
            s = uv_program_normal(s);
        }
    }
    precise float u = 1.0 - s;
    u = uv_program_normal(u);
    precise float a, b;
    vec4 result = vec4(0.0, 0.0, 0.0, 1.0);
    if (!hsv) {
        vec4 ca = uv_program_constant(first, colors + segment - 1u);
        vec4 cb = uv_program_constant(first, colors + segment);
        for (uint k = 0u; k < 3u; k++) {
            a = ca[k] * u;
            a = uv_program_normal(a);
            b = cb[k] * s;
            b = uv_program_normal(b);
            a = a + b;
            result[k] = uv_program_normal(a);
        }
        return result;
    }
    vec4 ha = uv_program_constant(first, colors + points + segment - 1u);
    vec4 hb = uv_program_constant(first, colors + points + segment);
    gap = hb.x - ha.x;
    gap = uv_program_normal(gap);
    precise float ha0 = ha.x, hb0 = hb.x;
    if (gap > 0.5) {
        ha0 = ha0 + 1.0;
        ha0 = uv_program_normal(ha0);
    }
    gap = ha0 - hb0;
    gap = uv_program_normal(gap);
    if (gap > 0.5) {
        hb0 = hb0 + 1.0;
        hb0 = uv_program_normal(hb0);
    }
    precise vec3 mixed;
    for (uint k = 0u; k < 3u; k++) {
        a = (k == 0u ? ha0 : ha[k]) * u;
        a = uv_program_normal(a);
        b = (k == 0u ? hb0 : hb[k]) * s;
        b = uv_program_normal(b);
        a = a + b;
        mixed[k] = uv_program_normal(a);
    }
    precise float hue = floor(mixed.x);
    hue = mixed.x - hue;
    hue = uv_program_normal(hue);
    for (uint k = 0u; k < 3u; k++) {
        w = hue * 6.0;
        w = uv_program_normal(w);
        w = w + (k == 0u ? 0.0 : (k == 1u ? 4.0 : 2.0));
        w = uv_program_normal(w);
        if (w >= 6.0) {
            w = w - 6.0;
            w = uv_program_normal(w);
        }
        w = w - 3.0;
        w = uv_program_normal(w);
        w = abs(w) - 1.0;
        w = uv_program_normal(w);
        w = w < 0.0 ? 0.0 : (1.0 < w ? 1.0 : w);
        w = 1.0 - w;
        w = uv_program_normal(w);
        w = mixed.y * w;
        w = uv_program_normal(w);
        w = 1.0 - w;
        w = uv_program_normal(w);
        w = mixed.z * w;
        w = uv_program_normal(w);
        result[k] = w < 0.0 ? 0.0 : (1.0 < w ? 1.0 : w);
    }
    return result;
}

// Hash und Startwerte wie scatter.f90 (cell_seed_of, noise_bits), in uint modulo 2^32.
uint uv_procedural_cell(uint seed, uint i, uint j) {
    return seed * 7919u + i * 104729u + j * 1299721u;
}

uint uv_procedural_bits(uint seed, uint index) {
    uint h = seed ^ (index << 13u);
    h = (h ^ (h >> 7u)) * 73244475u;
    h = (h ^ (h >> 11u)) * 73244475u;
    h = h ^ (h >> 15u);
    return h & 16777215u;
}

// Feste Wurzel (uv_sqrt32) für t = 1 − z² des Gradienten: t ist 0 oder liegt in [2⁻²³, 1] (z ein Vielfaches von 2⁻²³),
// alle Zwischenwerte sind normal, Flush to zero wäre wirkungslos und entfällt (Kosten). Kehrwurzel aus den Bits, drei
// Newton-Schritte, dann x · y korrigiert: Bit für Bit uv_sqrt32.
float uv_procedural_sqrt(float v) {
    if (v == 0.0) return 0.0;
    precise float y = uintBitsToFloat(0x5F375A86u - (floatBitsToUint(v) >> 1u));
    precise float h = 0.5 * v;
    precise float t;
    for (uint k = 0u; k < 3u; k++) {
        t = h * y;
        t = t * y;
        t = 1.5 - t;
        y = y * t;
    }
    precise float r = v * y;
    // Korrektur r + (0,5 · y) · (x − r · r): höchstens 1 ULP gegen die korrekt gerundete Wurzel.
    precise float e = r * r;
    e = v - e;
    h = 0.5 * y;
    e = h * e;
    r = r + e;
    return r;
}

// cos und sin von 2π · u / 2^24 (uv_quarter_turn32): Viertel aus den oberen zwei Bits, im Viertel feste Polynome. x ist 0
// oder mindestens 2⁻²², jedes Zwischenergebnis des Horner-Schemas normal (keine Auslöschung gegen den nächsten
// Beiwert): Flush to zero entfällt hier, das Ergebnis ist Bit für Bit das des Orakels.
vec2 uv_procedural_turn(uint u) {
    const uint COS_BITS[5] = uint[5](0x3F7FFFFFu, 0xBF9DE9D3u, 0x3E81DE83u, 0xBCAA7B18u, 0x3A60F901u);
    const uint SIN_BITS[5] = uint[5](0x3FC90FDAu, 0xBF255DDBu, 0x3DA333B7u, 0xBB991984u, 0x391E2604u);
    precise float x = float(u & 4194303u) * (1.0 / 4194304.0);
    precise float y = x * x;
    precise float a = uintBitsToFloat(COS_BITS[4]);
    precise float b = uintBitsToFloat(SIN_BITS[4]);
    for (int k = 3; k >= 0; k--) {
        a = a * y;
        a = a + uintBitsToFloat(COS_BITS[k]);
        b = b * y;
        b = b + uintBitsToFloat(SIN_BITS[k]);
    }
    b = b * x;
    switch ((u >> 22u) & 3u) {
    case 0u: return vec2(a, b);
    case 1u: return vec2(-b, a);
    case 2u: return vec2(-a, -b);
    default: return vec2(b, -a);
    }
}

// floor über eine Ganzzahl: x − floor(x) erkennt Mesa sonst als fract (Intel frc bleibt unter 1 und rundet anders als
// die Subtraktion: −2⁻³² − floor ergäbe 1 − 2⁻²⁴ statt 1). Ab 2²³ ist jede Float32 ganz.
float uv_procedural_floor(float x) {
    if (abs(x) >= 8388608.0) return x;
    float t = float(int(x));
    return t > x ? t - 1.0 : t;
}

// Quintische Kurve in der Folge des Rezeptkerns: ((t·t)·t)·((t·(6t − 15)) + 10).
float uv_procedural_curve(float t) {
    precise float a = 6.0 * t;  // P: Faktor 6
    a = a - 15.0;  // S: 15
    a = t * a;  // P: |6t − 15| ≥ 9, bei t = 0 verschwindet −0 im folgenden +10
    a = a + 10.0;  // S: 10
    precise float b = t * t;
    b = uv_program_normal(b);
    b = b * t;
    b = uv_program_normal(b);
    b = b * a;
    return uv_program_normal(b);
}

// Eine Oktave (lattice32): p in Zellen, Periode je Achse, Startwert seed; kind 1 Wert, 2 Perlin; dims 2 oder 3.
// Je Achse einmal umgebrochen, w₀ = (Zelle + 4P) mod P (+ 4P hält die Zelle positiv, auch nach dem
// Verzerren: Zelle + 4P liegt in [2P, 7P]), die zweite Ecke w₁ = w₀ + 1 oder 0 an P; (Zelle + 1) mod P ist dasselbe.
float uv_procedural_lattice(vec3 p, uvec3 period, uint seed, uint dims, uint kind) {
    precise vec3 f = vec3(0.0), s = vec3(0.0);
    uvec3 w0 = uvec3(0u), w1 = uvec3(0u);
    for (uint axis = 0u; axis < dims; axis++) {
        float cellf = uv_procedural_floor(p[axis]);
        f[axis] = p[axis] - cellf;  // S: ganzzahlige Zelle
        w0[axis] = uint(int(cellf) + 4 * int(period[axis])) % period[axis];
        w1[axis] = w0[axis] + 1u == period[axis] ? 0u : w0[axis] + 1u;
        s[axis] = uv_procedural_curve(f[axis]);
    }
    precise float value = 0.0, weight, t, d, dot, z = 0.0;
    for (uint corner = 0u; corner < (1u << dims); corner++) {
        weight = 1.0;
        uvec3 wrapped = uvec3(0u);
        for (uint axis = 0u; axis < dims; axis++) {
            uint bit = (corner >> axis) & 1u;
            wrapped[axis] = bit == 0u ? w0[axis] : w1[axis];
            if (bit == 0u) {
                t = 1.0 - s[axis];  // S: 1
            } else {
                t = s[axis];
            }
            weight = weight * t;
            weight = uv_program_normal(weight);
        }
        uint base = uv_procedural_cell(seed, wrapped.x, wrapped.y);
        uint h = uv_procedural_cell(base, wrapped.z, kind == 1u ? 0u : 1u);
        if (kind == 1u) {
            t = float(uv_procedural_bits(h, 0u)) * (1.0 / 16777216.0);
        } else {
            vec2 g = uv_procedural_turn(uv_procedural_bits(h, 1u));
            precise float gc = g.x, gs = g.y;
            if (dims == 3u) {
                h = uv_procedural_cell(base, wrapped.z, 2u);
                z = float(uv_procedural_bits(h, 2u)) * (1.0 / 16777216.0);
                z = 2.0 * z;  // P: Faktor 2
                z = z - 1.0;  // S: 1
                t = z * z;
                t = uv_program_normal(t);
                t = 1.0 - t;  // S: 1
                float radius = uv_procedural_sqrt(t);
                gc = radius * gc;
                gc = uv_program_normal(gc);
                gs = radius * gs;
                gs = uv_program_normal(gs);
            }
            d = f.x - float(corner & 1u);  // S: Eckbit 0 oder 1
            dot = gc * d;
            dot = uv_program_normal(dot);
            d = f.y - float((corner >> 1u) & 1u);  // S: Eckbit 0 oder 1
            t = gs * d;
            t = uv_program_normal(t);
            dot = dot + t;
            dot = uv_program_normal(dot);
            if (dims == 3u) {
                d = f.z - float((corner >> 2u) & 1u);  // S: Eckbit 0 oder 1
                t = z * d;
                t = uv_program_normal(t);
                dot = dot + t;
                dot = uv_program_normal(dot);
            }
            t = dot;
        }
        t = weight * t;
        t = uv_program_normal(t);
        value = value + t;
        value = uv_program_normal(value);
    }
    if (kind == 2u) {
        value = 0.5 * value;
        value = uv_program_normal(value);
        value = 0.5 + value;  // S: 0,5
    }
    value = value < 0.0 ? 0.0 : value;
    return 1.0 < value ? 1.0 : value;
}

// Wurzel eines Abstandsquadrats (uv_distance32): unter 2⁻⁶⁰ erst mal 2⁶⁴, danach mal 2⁻³² (exakt). So liegt
// das Argument der festen Wurzel in [2⁻⁶², ∞), jeder Zwischenwert ist normal, und das Weglassen des Flush to zero
// ändert kein Bit.
float uv_procedural_distance(float v) {
    if (v == 0.0) return 0.0;
    if (v < uintBitsToFloat(0x21800000u)) {
        precise float w = v * uintBitsToFloat(0x5F800000u);
        w = uv_procedural_sqrt(w);
        w = w * uintBitsToFloat(0x2F800000u);
        return w;
    }
    return uv_procedural_sqrt(v);
}

// Fester Kehrwert (uv_reciprocal32) für einen Abstand d ab 10⁻⁵: Startwert aus den Bits, drei Newton-Schritte,
// eine Korrektur. Alle Zwischenwerte normal, Flush to zero entfällt.
float uv_procedural_reciprocal(float d) {
    precise float y = uintBitsToFloat(0x7EF311C7u - floatBitsToUint(d));
    precise float t;
    for (uint k = 0u; k < 3u; k++) {
        t = d * y;
        t = 2.0 - t;
        y = y * t;
    }
    t = d * y;
    t = 1.0 - t;
    t = y * t;
    y = y + t;
    return y;
}

// Zellschritt von Worley (als eigene Funktion): der Punkt der Zelle mit Versatz off (umgebrochen w) relativ
// zum Rest f, (off + r) − f je Achse mit der Zufallszahl r der Spur Achse; liefert das Abstandsquadrat, links nach rechts.
float uv_procedural_worley_spot(ivec3 off, uvec3 w, uint seed, uint dims, vec3 f, out vec3 spot) {
    uint base = uv_procedural_cell(seed, w.x, w.y);
    precise float dd = 0.0, t;
    spot = vec3(0.0);
    for (uint axis = 0u; axis < dims; axis++) {
        uint h = uv_procedural_cell(base, w.z, axis + 1u);
        t = float(uv_procedural_bits(h, axis + 1u)) * (1.0 / 16777216.0);
        t = float(off[axis]) + t;  // S: ganzzahliger Versatz, Hash auf dem 2⁻²⁴-Raster
        t = t - f[axis];  // S: Versatz + Hash ist null oder mindestens 2⁻²⁴ im Betrag
        spot[axis] = t;
        t = t * t;
        t = uv_program_normal(t);
        dd = dd + t;
        dd = uv_program_normal(dd);
    }
    return dd;
}

// Beitrag eines Punkts s zur Kante (nur 2D) gegen den nächsten c wie der Kern: ((s + c) · 0,5) · (s − c)
// achsweise, mal 1/|s − c|, nie unter 0; liefert das Kleinere davon und value. Gleiche Punkte (|s − c|² unter
// Float32(10⁻¹⁰)) zählen nicht, auch c selbst (|c − c|² = 0): So darf c mitlaufen, wie im Orakel, das c auslässt und
// jeden Punkt unter der Schwelle ebenso. Das Kleinste hängt nicht von der Folge ab (−0 gibt es nach dem Flush nicht).
float uv_procedural_edge_of(vec2 s, vec2 c, float value) {
    precise float span = 0.0, w, m, dot;
    precise vec2 e = vec2(0.0);
    for (uint axis = 0u; axis < 2u; axis++) {
        w = s[axis] - c[axis];
        w = uv_program_normal(w);
        e[axis] = w;
        w = w * w;
        w = uv_program_normal(w);
        span = span + w;
        span = uv_program_normal(span);
    }
    if (span < uintBitsToFloat(0x2EDBE6FFu)) return value;
    span = uv_procedural_distance(span);
    w = uv_procedural_reciprocal(span);
    dot = 0.0;
    for (uint axis = 0u; axis < 2u; axis++) {
        m = s[axis] + c[axis];
        m = uv_program_normal(m);
        m = 0.5 * m;
        m = uv_program_normal(m);
        m = m * e[axis];
        m = uv_program_normal(m);
        dot = dot + m;
        dot = uv_program_normal(dot);
    }
    dot = dot * w;
    dot = uv_program_normal(dot);
    dot = dot < 0.0 ? 0.0 : dot;
    return dot < value ? dot : value;
}

// Untere Schranke des Abstandsquadrats einer Zelle mit Versatz off, je Achse o = 0 → 0, +1 → (1 − f)²
// (bp), −1 → f² (bm), ±2 → 1, summiert in derselben Achsfolge mit denselben Flushes wie das Abstandsquadrat. Beweis
// dd ≥ Schranke: fl und Flush sind auf [0, ∞) monoton; o = +1: t = fl(fl(1 + r) − f) ≥ fl(1 − f) ≥ 0; o = −1:
// fl(−1 + r) ≤ 0, also t ≤ −f; o = ±2: |t| ≥ 1 (fl(−2 + (1 − 2⁻²⁴)) ist unter Runden zur geraden Stelle genau −1,
// also t = fl(−1 − f) ≤ −1). Je Achse t² ≥ Schranke, die Summen folgen.
float uv_procedural_worley_bound(ivec3 off, vec3 bm, vec3 bp, uint dims) {
    precise float bound = 0.0, b;
    for (uint axis = 0u; axis < dims; axis++) {
        int o = off[axis];
        b = o == 0 ? 0.0 : (o == 1 ? bp[axis] : (o == -1 ? bm[axis] : 1.0));
        bound = bound + b;
        bound = uv_program_normal(bound);
    }
    return bound;
}

// Eine Oktave Worley (worley32): p in Zellen, Periode je Achse, Startwert seed, kind 3 F1, 4 F2, 5 Differenz,
// 6 Kante; dims 2 (5 × 5 Zellen wie der Kern) oder 3 (3 × 3 × 3). Punkte relativ zum Rest f, Auswahl über
// Abstandsquadrate mit strengem Kleiner (bei gleichem Abstand gilt der erste in der Folge des Kerns z, y, x).
// Ergebnis Bit für Bit wie bei vollem Durchlauf aller Zellen, aber billiger; eine Schleife über die Zellen in fester
// Folge (Mitte, Nachbarn über Flächen, Kanten, Ecken; in 2D danach der Ring):
// - Je Achse einmal umgebrochen, w₀ = (Zelle + 4P) mod P, die Nachbarn w₀ + o mit zweimal „unter 0: + P“ und
//   zweimal „ab P: − P“ (bei P = 1 überspringt |o| = 2 mehr als eine Periode; bei P = 2 genügt schon eine Runde);
//   (Zelle + o) mod P ist dasselbe. Ohne die zweite Runde hasht P = 1 mit |o| = 2 eine falsche Zelle (−1 bzw. 1), deren
//   unabhängiger Punkt etwa d₂ der Differenz ändert.
// - Schranke (F1, F2, Differenz): d₁ und d₂ (mit Vielfachheit) hängen nicht von der Folge ab. Eine Zelle rechnet nur,
//   wenn ihre Schranke unter d₁ (F1) bzw. d₂ liegt (aus Schranke ≥ d folgt dd ≥ d, das strenge Kleiner ändert dann
//   nichts). Jede Ringzelle hat Schranke ≥ 1: Ist d nach den inneren neun höchstens 1, entfällt der Ring ganz.
// - Schranke (Kante): die inneren 3 × 3 in der Folge des Kerns (bei gleich nahen Punkten stellt der erste c). Ist dort
//   d₁ < 1, kann kein Ringpunkt (dd ≥ 1) c stellen oder ihm gleichkommen; der Ring zählt dann nur, wenn er
//   das Kleinste unterbieten kann: Für Ringpunkte ist (|s|² − |c|²)/(2 |s − c|) ≥ (|s| − |c|)/2 ≥ (1 − √d₁)/2. Rand
//   2⁻¹⁴: jeder Summand des Skalarprodukts ist höchstens 3 |s − c|, sein Rundungsfehler O(2⁻²³ · |s − c|); mal
//   1/|s − c| kürzt sich |s − c| heraus, der Fehler von dot · w samt Treiber-sqrt der Schranke bleibt unter 2·10⁻⁶ ≪
//   2⁻¹⁴ (die Treiberwurzel ist erlaubt: nur die Entscheidung hängt an ihr). Bei d₁ ≥ 1 kann der Ring c stellen: dann
//   alle 25 Punkte, die Kante danach. Das Kleinste hängt nicht von der Folge ab (−0 gibt es nach dem Flush nicht).
float uv_procedural_worley(vec3 p, uvec3 period, uint seed, uint dims, uint kind) {
    // Folge der Zellen, gepackt (eine Zahl statt eines Vektors: kleinerer Code). 2D: die inneren 3 × 3 (Mitte, Flächen,
    // Ecken), dann der Ring, (x + 2) + 8 · (y + 2); 3D: Mitte, 6 Flächen, 12 Kanten, 8 Ecken, (x + 1) + 4 · (y + 1) +
    // 16 · (z + 1).
    const uint ORDER2[25] = uint[25](18u, 19u, 17u, 26u, 10u, 27u, 25u, 11u, 9u,
        0u, 1u, 2u, 3u, 4u, 8u, 12u, 16u, 20u, 24u, 28u, 32u, 33u, 34u, 35u, 36u);
    const uint ORDER3[27] = uint[27](21u, 22u, 20u, 25u, 17u, 37u, 5u, 26u, 24u, 18u, 16u, 38u, 36u, 6u, 4u, 41u, 33u,
        9u, 1u, 42u, 40u, 34u, 32u, 10u, 8u, 2u, 0u);
    precise vec3 f = vec3(0.0), bm = vec3(0.0), bp = vec3(0.0);
    precise float u;
    // Umgebrochene Zelle je Achse und Versatz −2..2 (Platz axis · 5 + o + 2); in 2D liest z nur o = 0.
    uint wr[15];
    wr[12] = 0u;
    int reach = dims == 3u ? 1 : 2;
    for (uint axis = 0u; axis < dims; axis++) {
        float cellf = uv_procedural_floor(p[axis]);
        f[axis] = p[axis] - cellf;  // S: ganzzahlige Zelle
        int size = int(period[axis]);
        int w0 = int(uint(int(cellf) + 4 * size) % period[axis]);
        for (int o = -reach; o <= reach; o++) {
            int v = w0 + o;
            if (v < 0) v += size;
            if (v < 0) v += size;
            if (v >= size) v -= size;
            if (v >= size) v -= size;
            wr[axis * 5u + uint(o + 2)] = uint(v);
        }
        u = 1.0 - f[axis];
        u = uv_program_normal(u);
        u = u * u;
        bp[axis] = uv_program_normal(u);
        u = f[axis] * f[axis];
        bm[axis] = uv_program_normal(u);
    }
    precise float d1 = 1.0e30, d2 = 1.0e30, dd, t, value = 1.0;
    vec3 spot;
    if (kind == 6u) {
        // Kante (nur 2D): die inneren 3 × 3 in der Folge des Kerns (j, dann i; bei gleichem Abstand der erste).
        vec2 inner[9];
        uint best = 0u, n = 0u;
        for (int j = -1; j <= 1; j++) {
            for (int i = -1; i <= 1; i++) {
                dd = uv_procedural_worley_spot(ivec3(i, j, 0), uvec3(wr[uint(i + 2)], wr[5u + uint(j + 2)], 0u), seed, 2u,
                                               f, spot);
                inner[n] = spot.xy;
                if (dd < d1) {
                    d1 = dd;
                    best = n;
                }
                n++;
            }
        }
        // Bei d₁ < 1 steht c fest, und der Ring zählt nur, wenn er das Kleinste der inneren unterbieten kann. Sonst
        // (selten) kann ein Ringpunkt c stellen: erst c über den Ring in der Folge des Kerns (bei gleichem Abstand
        // gewinnt der frühere Platz im Kern, (y + 2) · 5 + x + 2; die inneren behalten ihren Platz), dann die Kante über
        // alle, die Ringpunkte noch einmal gerechnet (kein Feld des Rings im häufigen Weg).
        bool settled = d1 < 1.0;
        vec2 c = inner[best];
        if (!settled) {
            int key = (int(best / 3u) + 1) * 5 + int(best % 3u) + 1;
            for (uint r = 9u; r < 25u; r++) {
                ivec2 off = ivec2(int(ORDER2[r] & 7u) - 2, int(ORDER2[r] >> 3u) - 2);
                dd = uv_procedural_worley_spot(ivec3(off, 0), uvec3(wr[uint(off.x + 2)], wr[5u + uint(off.y + 2)], 0u),
                                               seed, 2u, f, spot);
                int at = (off.y + 2) * 5 + off.x + 2;
                if (dd < d1 || (dd == d1 && at < key)) {
                    d1 = dd;
                    key = at;
                    c = spot.xy;
                }
            }
        }
        for (uint s = 0u; s < 9u; s++) value = uv_procedural_edge_of(inner[s], c, value);
        if (!settled || !(value <= 0.5 * (1.0 - sqrt(d1)) - (1.0 / 16384.0))) {
            for (uint r = 9u; r < 25u; r++) {
                ivec2 off = ivec2(int(ORDER2[r] & 7u) - 2, int(ORDER2[r] >> 3u) - 2);
                uv_procedural_worley_spot(ivec3(off, 0), uvec3(wr[uint(off.x + 2)], wr[5u + uint(off.y + 2)], 0u), seed,
                                          2u, f, spot);
                value = uv_procedural_edge_of(spot.xy, c, value);
            }
        }
    } else {
        // F1, F2, Differenz: eine Schleife fester Länge (ohne break, damit der Treiber sie ganz abrollt). Der Ring (2D)
        // nur für die Differenz und nur, wenn d₂ nach den inneren neun über 1 liegt: Jeder Ringpunkt hat dd ≥ 1, und die
        // Abstandswurzel jeder Float32 ab 1 ist mindestens 1 (geprüft über alle Float32 in [1, 2)): F1 und
        // F2 mit d über 1 begrenzt das Ende ohnehin auf 1, mit oder ohne Ring.
        bool ring = true;
        for (uint n = 0u; n < (dims == 3u ? 27u : (kind == 5u ? 25u : 9u)); n++) {
            if (dims == 2u && n == 9u) ring = d2 > 1.0;
            if (!ring) continue;
            uint code = dims == 3u ? ORDER3[n] : ORDER2[n];
            ivec3 off = dims == 3u ? ivec3(code & 3u, (code >> 2u) & 3u, code >> 4u) - 1
                                   : ivec3(int(code & 7u) - 2, int(code >> 3u) - 2, 0);
            t = uv_procedural_worley_bound(off, bm, bp, dims);
            if (t >= (kind == 3u ? d1 : d2)) continue;
            dd = uv_procedural_worley_spot(off, uvec3(wr[uint(off.x + 2)], wr[5u + uint(off.y + 2)],
                                           wr[10u + uint(off.z + 2)]), seed, dims, f, spot);
            if (dd < d1) {
                d2 = d1;
                d1 = dd;
            } else if (dd < d2) {
                d2 = dd;
            }
        }
        if (kind == 3u) {
            value = uv_procedural_distance(d1);
        } else if (kind == 4u) {
            value = uv_procedural_distance(d2);
        } else {
            value = uv_procedural_distance(d2);
            t = uv_procedural_distance(d1);
            value = value - t;  // S: Abstand aus geflushtem Quadrat, null oder mindestens 2⁻⁶³
        }
    }
    value = value < 0.0 ? 0.0 : value;
    return 1.0 < value ? 1.0 : value;
}

// Größe des Bildpunkts in Zellen der ersten Oktave: größter Betrag über die gelesenen Achsen von max(|∂aᵢ/∂x|,
// |∂aᵢ/∂y|) · Pᵢ, aus dem Eingangsregister a (vor frac und Verzerren: keine Naht an Kachelgrenzen). Im einheitlichen
// Ablauf zu rufen (vor jeder Verzweigung je Bildpunkt).
float uv_procedural_footprint(vec4 a, uint p, uint first) {
#ifdef UV_PROGRAM_GIVEN_FOOTPRINT
    return uv_program_given_footprint();
#else
    vec3 slope = uv_program_slope(a);
    vec4 c0 = uv_program_constant(first, p & 131071u);
    precise float s = slope.x * c0.x;
    precise float e = slope.y * c0.y;
    s = max(s, e);
    if (((p >> 20u) & 1u) != 0u) {
        e = slope.z * c0.z;
        s = max(s, e);
    }
    return s;
#endif
}

// Richtung v normiert, über den größten Betrag (m = max |vᵢ|, u = v / m, u / |u|); null, NaN oder ∞ scheitern.
vec3 uv_procedural_unit(vec3 v, out bool failed) {
    float m = max(max(abs(v.x), abs(v.y)), abs(v.z));
    failed = !(m > 0.0) || uv_program_infinite(m);
    if (failed) return vec3(0.0);
    precise vec3 u = v / m;
    precise float sum = u.x * u.x;
    precise float part = u.y * u.y;
    sum = sum + part;
    part = u.z * u.z;
    sum = sum + part;
    float size = sqrt(sum);
    return u / size;
}

// Operation 61 uv-frame: Richtung t aus dem Tangentenraum der Koordinate c (T = Gradient von c.x längs der
// Fläche, B = Gegenrichtung des Gradienten von c.y, wie tangent_normal in mesh.frag: Grün nach Bild-oben) um die
// Normale n in die Welt, normiert. Der Rahmen kommt aus den Ableitungen des Bildpunkts (einheitlicher Ablauf, vor jeder
// Verzweigung je Bildpunkt); ohne brauchbaren Rahmen und ohne Nachbarn (Prüfkern, Orakel: UV_PROGRAM_GIVEN_FOOTPRINT)
// ist das Ergebnis n normiert. Der Einbinder stellt bool uv_program_coordinate_frame(vec2 c, vec3 n, out vec3 tangent,
// out vec3 bitangent) bereit. Fehler (Bit oder nicht endlich in t.xyz, c.xy, n.xyz, n oder Ergebnis null): alle vier.
vec4 uv_procedural_uv_frame(vec4 t, vec4 c, vec4 n, bool wild, out bool failed) {
    vec3 tangent = vec3(0.0), bitangent = vec3(0.0);
#ifdef UV_PROGRAM_GIVEN_FOOTPRINT
    bool framed = false;
#else
    bool framed = uv_program_coordinate_frame(c.xy, n.xyz, tangent, bitangent);
#endif
    // Vor der Quadratsumme durch den größten Betrag geteilt: Sehr große und sehr kleine
    // endliche Richtungen laufen weder über noch auf null; wie die Orakel in uv_programs.f90 (Operation UV_OP_UV_FRAME).
    vec4 r = vec4(0.0);
    vec3 axis = uv_procedural_unit(n.xyz, failed);
    failed = failed || wild;
    if (!failed) {
        precise vec3 mapped = axis;
        if (framed) mapped = tangent * t.x + bitangent * t.y + axis * t.z;
        r.xyz = uv_procedural_unit(mapped, failed);
    }
    return failed ? vec4(0.0) : r;
}

// Blende einer Oktave an der Größe s des Bildpunkts: f = 1 − saturate((s − s₀) · fl(1/(s₁ − s₀))), NaN gilt als ganz
// ausgeblendet (f = 0). f fällt monoton in s (auch über ∞), und s verdoppelt sich je Oktave: Ist f einmal 0, bleibt es 0.
float uv_procedural_fade(float s, vec4 c2) {
    precise float f = s - c2.y;
    f = uv_program_normal(f);
    f = f * c2.w;
    f = uv_program_normal(f);
    f = f < 1.0 ? f : 1.0;
    f = f < 0.0 ? 0.0 : f;
    f = 1.0 - f;  // S: 1
    return f;
}

// Operation 58 (uv_noise32): Angabe p (Bits 0–16 Verweis, 17–19 Art (1 Wert, 2 Perlin, 3..6 Worley), 20 3D, 21–23
// Oktaven − 1, 24–25 Modus, 26 Verzerren), Koordinate a (endlich), Größe des Bildpunkts footprint. Ergebnis v in 0..1.
float uv_procedural_noise(vec3 a, uint p, uint first, float footprint) {
    uint at = p & 131071u;
    uint kind = (p >> 17u) & 7u;
    uint dims = ((p >> 20u) & 1u) != 0u ? 3u : 2u;
    uint octaves = ((p >> 21u) & 7u) + 1u;
    uint mode = (p >> 24u) & 3u;
    vec4 c0 = uv_program_constant(first, at);
    vec4 c1 = uv_program_constant(first, at + 1u);
    vec4 c2 = uv_program_constant(first, at + 2u);
    uvec3 period = uvec3(uint(c0.x), uint(c0.y), dims == 3u ? uint(c0.z) : 1u);
    uint seed = uint(c0.w) + uint(c1.x) * 65536u;
    precise vec3 q = vec3(0.0), pk = vec3(0.0);
    precise float x, t, f, g;
    for (uint axis = 0u; axis < dims; axis++) {
        x = uv_program_normal(a[axis]);
        float below = uv_procedural_floor(x);
        q[axis] = x - below;  // S: ganzzahliger Boden
    }
    // Blende vor dem Gitter. Bei f = 0 ist vₖ · f = +0 für jedes vₖ in [0, 1], die Oktave also Bit für Bit
    // der Mittelwert: Gitter und Modus entfallen. Ist schon f₁ = 0, wird q nie gelesen, und das Verzerren entfällt auch.
    precise float s = uv_program_normal(footprint);
    if (((p >> 26u) & 1u) != 0u && uv_procedural_fade(s, c2) > 0.0) {
        // Verzerren wie der Kern: je Achse ein Perlin mit cell_seed_of(seed, Achse, 93) an q · P, dann q + warp · (n − 0,5).
        precise vec3 shift = vec3(0.0);
        for (uint axis = 0u; axis < dims; axis++) {
            pk[axis] = q[axis] * float(period[axis]);  // P: Periode ≥ 1
        }
        for (uint axis = 0u; axis < dims; axis++) {
            x = uv_procedural_lattice(pk, period, uv_procedural_cell(seed, axis + 1u, 93u), dims, 2u);
            shift[axis] = x - 0.5;  // S: 0,5
        }
        for (uint axis = 0u; axis < dims; axis++) {
            t = c1.y * shift[axis];
            t = uv_program_normal(t);
            t = q[axis] + t;
            q[axis] = uv_program_normal(t);
        }
    }
    precise float acc = 0.0, weight = 1.0;
    for (uint k = 1u; k <= octaves; k++) {
        // Das Gitter vor dem Zweig, die Blende je Oktave neu (keine über die Schleife getragene Blende; die wäre bei
        // Wert und Perlin 2D nah 3–4 % langsamer).
        uvec3 scaled = period << (k - 1u);
        for (uint axis = 0u; axis < dims; axis++) {
            pk[axis] = q[axis] * float(scaled[axis]);  // P: Oktavperiode ≥ 1
        }
        f = uv_procedural_fade(s, c2);
        x = 0.0;
        if (f > 0.0) {
            if (kind <= 2u) {
                x = uv_procedural_lattice(pk, scaled, uv_procedural_cell(seed, k, 0u), dims, kind);
            } else {
                x = uv_procedural_worley(pk, scaled, uv_procedural_cell(seed, k, 0u), dims, kind);
            }
            if (mode == 1u) {
                t = 2.0 * x;  // P: Faktor 2
                t = t - 1.0;  // S: 1
                t = 1.0 - abs(t);  // S: 1
                x = t * t;
                x = uv_program_normal(x);
            } else if (mode == 2u) {
                t = 2.0 * x;  // P: Faktor 2
                t = t - 1.0;  // S: 1
                x = abs(t);
            }
        }
        // Blende f (oben): bei s = 0 ist f = 1 und die Oktave bleibt Bit für Bit (v · 1 + m · 0).
        g = 1.0 - f;  // S: 1
        g = c2.x * g;
        g = uv_program_normal(g);
        x = x * f;
        x = uv_program_normal(x);
        x = x + g;
        x = uv_program_normal(x);
        t = weight * x;
        t = uv_program_normal(t);
        acc = acc + t;
        acc = uv_program_normal(acc);
        weight = weight * c1.z;
        weight = uv_program_normal(weight);
        s = s * 2.0;  // P: Faktor 2
    }
    acc = acc * c1.w;
    acc = uv_program_normal(acc);
    acc = 1.0 < acc ? 1.0 : acc;
    return acc < 0.0 ? 0.0 : acc;
}

// Muster live (Operation 60, pattern), eigene Datei; nutzt floor, Hash, Kurve, Abstandswurzel und Kehrwert von oben.
#include "uv_pattern.glsl"
