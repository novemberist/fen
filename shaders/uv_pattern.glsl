// Muster live (Operation 60, pattern), Schritt für Schritt wie uv_pattern32 in src/assets/uv_pattern.f90.
// Eingebunden aus uv_procedural.glsl (nutzt dessen floor über eine Ganzzahl, Hash, Kurve, Abstandswurzel und festen
// Kehrwert). Die Eingänge werden geflusht. Markierte Schritte erfüllen Regel S oder P aus uv_procedural.glsl.

// Angabe p (Bits 0–16 Verweis, 17–19 Art: 1 brick, 2 tile, 3 hex, 4 checker, 5 stripes, 6 dots, 7 radial), Koordinate
// a (endlich), Größe des Bildpunkts footprint in Zellen. Ergebnis (out, mortar, cell, out), je 0..1.
vec4 uv_procedural_pattern(vec2 a, uint p, uint first, float footprint) {
    // Float32(10⁻⁵), Float32(√3/2), Float32(0,2), 2⁻¹⁶ als Bits wie im Orakel.
    float narrow = uintBitsToFloat(0x3727C5ACu), row_height = uintBitsToFloat(0x3F5DB3D7u);
    float fifth = uintBitsToFloat(0x3E4CCCCDu), sharp = uintBitsToFloat(0x37800000u);
    uint at = p & 131071u;
    uint kind = (p >> 17u) & 7u;
    vec4 c0 = uv_program_constant(first, at);
    vec4 c1 = uv_program_constant(first, at + 1u);
    vec4 c2 = uv_program_constant(first, at + 2u);
    vec4 c3 = uv_program_constant(first, at + 3u);
    uvec2 period = uvec2(uint(c0.x), uint(c0.y));
    uint seed = uint(c0.z) + uint(c0.w) * 65536u;
    precise vec2 pc, f;
    ivec2 cell;
    precise float x, t, e, r, l, dx, dy, dd;
    for (uint axis = 0u; axis < 2u; axis++) {
        x = uv_program_normal(a[axis]);
        float below = uv_procedural_floor(x);
        x = x - below;  // S: ganzzahliger Boden
        pc[axis] = x * float(period[axis]);  // P: Periode ≥ 1
        float cellf = uv_procedural_floor(pc[axis]);
        f[axis] = pc[axis] - cellf;  // S: ganzzahlige Zelle
        cell[axis] = int(cellf);
    }
    // Stufe 1 nimmt σ = saturate(s) mit NaN → 0, die Blende s ungeklemmt.
    precise float s = uv_program_normal(footprint);
    float sigma = s >= 1.0 ? 1.0 : (s > 0.0 ? s : 0.0);
    // 1/σ ab 10⁻⁵ (Beginn der Verbreiterung), 2⁻¹⁶ ist nur die Schwelle des Achsfilters.
    float rw = sigma >= narrow ? uv_procedural_reciprocal(sigma) : 1.0;
    precise float half_w, out_v, mortar, tone = 1.0;
    float cell_value = 0.0;
    uvec2 wrapped;
    if (kind == 4u || kind == 5u) {
        // Ein Achsfilter für Schachbrett und Streifen: je Achse ist die Zelle auf [g, 1) gefüllt (Streifen g = gap,
        // Schachbrett g = 0 mit den Nachbarn der anderen Parität); a der Anteil des Fensters in den Nachbarzellen,
        // b der in der eigenen, je mal 1/σ. Unter 2⁻¹⁶ die harte Kante.
        half_w = 0.5 * sigma;
        half_w = uv_program_normal(half_w);
        float g = kind == 5u ? c1.x : 0.0;
        precise vec2 o;
        for (uint axis = 0u; axis < (kind == 4u ? 2u : 1u); axis++) {
            o[axis] = float(uint(cell[axis]) & 1u);
            if (sigma >= sharp) {
                l = half_w - f[axis];  // S: σ/2 ≥ 2⁻¹⁷
                l = l < 0.0 ? 0.0 : l;
                r = f[axis] + half_w;  // S: σ/2 ≥ 2⁻¹⁷
                e = f[axis] - half_w;  // S: σ/2 ≥ 2⁻¹⁷
                t = 1.0 < r ? 1.0 : r;
                e = e < g ? g : e;
                t = t - e;  // S: min(1, f + σ/2) ≥ 2⁻¹⁷
                t = t < 0.0 ? 0.0 : t;
                e = 1.0 + g;  // S: 1
                r = r - e;  // S: 1 + g ≥ 1
                r = r < 0.0 ? 0.0 : r;
                l = l + r;
                l = uv_program_normal(l);
                l = l * rw;
                l = uv_program_normal(l);
                t = t * rw;
                t = uv_program_normal(t);
                if (kind == 5u) {
                    out_v = l + t;
                    out_v = uv_program_normal(out_v);
                    out_v = 1.0 < out_v ? 1.0 : out_v;
                } else if (o[axis] == 1.0) {
                    o[axis] = 1.0 - l;  // S: 1
                } else {
                    o[axis] = l;
                }
            } else if (kind == 5u) {
                out_v = f.x >= g ? 1.0 : 0.0;
            }
        }
        if (kind == 4u) {
            // oₓ · (1 − o_y) + (1 − oₓ) · o_y (hart die Parität von Zelle x + Zelle y).
            t = 1.0 - o.y;  // S: 1
            t = o.x * t;
            t = uv_program_normal(t);
            e = 1.0 - o.x;  // S: 1
            e = e * o.y;
            e = uv_program_normal(e);
            out_v = t + e;
            out_v = uv_program_normal(out_v);
        }
        mortar = 1.0 - out_v;  // S: 1
        wrapped = uvec2(cell + 4 * ivec2(period)) % period;
        cell_value = float(uv_procedural_bits(uv_procedural_cell(seed, wrapped.x, wrapped.y), 3u)) * (1.0 / 16777216.0);
    } else {
        bool round_kind = kind >= 6u;
        if (round_kind) {
            // dots und radial (gap = bevel, von der Engine): u = r − (0,5 − gap), r über die Abstandswurzel.
            dx = f.x - 0.5;  // S: 0,5
            dy = f.y - 0.5;  // S: 0,5
            dd = dx * dx;
            dd = uv_program_normal(dd);
            t = dy * dy;
            t = uv_program_normal(t);
            dd = dd + t;  // S: dx² ist null oder mindestens 2⁻⁵⁰ (Abstand zu 0,5)
            r = uv_procedural_distance(dd);
            e = 0.5 - c1.x;  // S: 0,5
            e = r - e;  // S: 0,5 − gap ist null oder mindestens 2⁻²⁵
            wrapped = uvec2(cell + 4 * ivec2(period)) % period;
        } else {
            precise float d;
            if (kind == 3u) {
                // Sechseck: nächster von 3 × 3 Mittelpunkten über Abstandsquadrate (strenges Kleiner), dann
                // d = 0,5 − max(|δx|, 0,5 · |δx| + h · |δy|); die Zelle erst für den Gewinner umgebrochen.
                precise float z = pc.y * row_height;
                z = uv_program_normal(z);
                int row = cell.y;
                precise float best = 1.0e30, bx = 0.0, by = 0.0;
                ivec2 chosen = ivec2(cell.x, row);
                for (int j = row - 1; j <= row + 1; j++) {
                    for (int i = cell.x - 1; i <= cell.x + 1; i++) {
                        x = float(i) + 0.5 * float(uint(j) & 1u);  // S: ganze Spalte und halbes Zeilenbit
                        dx = pc.x - x;  // S: Mittelpunkt auf dem Halbraster
                        x = float(j) * row_height;  // P: ganze Zeile, null oder mindestens 1 im Betrag
                        dy = z - x;  // S: Zeilenmitte null oder mindestens eine Zeilenhöhe im Betrag
                        dd = dx * dx;
                        dd = uv_program_normal(dd);
                        t = dy * dy;
                        t = uv_program_normal(t);
                        dd = dd + t;
                        dd = uv_program_normal(dd);
                        if (dd < best) {
                            best = dd;
                            chosen = ivec2(i, j);
                            bx = dx;
                            by = dy;
                        }
                    }
                }
                t = abs(bx);
                e = 0.5 * t;
                e = uv_program_normal(e);
                x = row_height * abs(by);
                x = uv_program_normal(x);
                e = e + x;
                e = uv_program_normal(e);
                t = e > t ? e : t;
                d = 0.5 - t;  // S: 0,5
                cell = chosen;
            } else {
                if (kind == 1u) {
                    // Ziegel: ungerade Zeilen um offset verschoben, unter 0 eine Periode weiter.
                    x = pc.x;
                    if ((uint(cell.y) & 1u) == 1u) {
                        x = x - c2.x;
                        x = uv_program_normal(x);
                    }
                    if (x < 0.0) {
                        x = x + float(period.x);  // S: ganze Periode
                    }
                    float cellf = uv_procedural_floor(x);
                    f.x = x - cellf;  // S: ganzzahlige Zelle
                    cell.x = int(cellf);
                }
                t = 1.0 - f.x;  // S: 1
                t = f.x < t ? f.x : t;
                e = 1.0 - f.y;  // S: 1
                e = f.y < e ? f.y : e;
                d = e < t ? e : t;
            }
            wrapped = uvec2(cell + 4 * ivec2(period)) % period;
            uint h = uv_procedural_cell(seed, wrapped.x, wrapped.y);
            t = float(uv_procedural_bits(h, 1u)) * (1.0 / 16777216.0);
            t = c1.z * t;
            t = uv_program_normal(t);
            precise float shift = t * fifth;
            shift = uv_program_normal(shift);
            t = float(uv_procedural_bits(h, 2u)) * (1.0 / 16777216.0);
            t = c1.w * t;
            t = uv_program_normal(t);
            tone = 1.0 - t;  // S: 1
            e = d - c1.x;
            e = uv_program_normal(e);
            e = e - shift;
            e = uv_program_normal(e);
        }
        // Profil: bis σ ≤ b der Kern (e · k), sonst um die Mitte auf σ verbreitert.
        float wide = c1.y > narrow ? c1.y : narrow;
        if (sigma <= wide) {
            t = e * c2.y;  // P: Kehrwert der Breite ≥ 2
        } else {
            half_w = 0.5 * wide;
            half_w = uv_program_normal(half_w);
            e = e - half_w;  // S: halbe Mindestbreite ≥ 0,5 · 10⁻⁵ (Float32)
            half_w = 0.5 * sigma;
            half_w = uv_program_normal(half_w);
            e = e + half_w;  // S: σ größer als die Mindestbreite
            t = e * rw;
            t = uv_program_normal(t);
        }
        t = t < 0.0 ? 0.0 : t;
        t = 1.0 < t ? 1.0 : t;
        precise float curve = uv_procedural_curve(t);
        if (round_kind) {
            out_v = 1.0 - curve;  // S: 1
            mortar = 1.0 - out_v;  // S: 1
        } else {
            out_v = curve * tone;
            out_v = uv_program_normal(out_v);
            mortar = 1.0 - curve;  // S: 1
        }
        if (kind != 7u) {
            cell_value = float(uv_procedural_bits(uv_procedural_cell(seed, wrapped.x, wrapped.y), 3u))
                         * (1.0 / 16777216.0);
        }
    }
    // Stufe 2: Blende zum Mittelwert wie beim Rauschen (bei s = 0 Bit für Bit, NaN oder ∞ ganz m).
    precise float fade = s - c2.z;
    fade = uv_program_normal(fade);
    fade = fade * c3.x;
    fade = uv_program_normal(fade);
    fade = fade < 1.0 ? fade : 1.0;
    fade = fade < 0.0 ? 0.0 : fade;
    fade = 1.0 - fade;  // S: 1
    precise float rest = 1.0 - fade;  // S: 1
    precise vec3 v = vec3(out_v, mortar, cell_value);
    for (uint k = 0u; k < 3u; k++) {
        precise float g = c3[k + 1u] * rest;
        g = uv_program_normal(g);
        x = v[k] * fade;
        x = uv_program_normal(x);
        x = x + g;
        x = uv_program_normal(x);
        x = x < 0.0 ? 0.0 : x;
        v[k] = 1.0 < x ? 1.0 : x;
    }
    return vec4(v, v.x);
}
