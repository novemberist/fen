// Eine Anweisung: Operation op, Ziel to, Quellen s (zur Basis 8), Angabe p. Schreibt alle vier Komponenten des Ziels
// und dessen Fehlerbits in bad (vier je Register, Bit k für Komponente k). first: erster Konstantenvierer.
void UV_STEP_NAME(uint op, uint to, uint s, uint p, uint first, UvProgramInputs inputs, inout vec4 r0,
                     inout vec4 r1, inout vec4 r2, inout vec4 r3, inout vec4 r4, inout vec4 r5, inout vec4 r6,
                     inout vec4 r7, inout uint bad) {
#ifdef UV_STEP_HEAVY
    if (op == 0u) return;
#endif
    vec4 a = uv_program_get(s, r0, r1, r2, r3, r4, r5, r6, r7);
    vec4 b = uv_program_get(s >> 3u, r0, r1, r2, r3, r4, r5, r6, r7);
    uint ba = (bad >> (4u * (s & 7u))) & 15u;
    uint bb = (bad >> (4u * ((s >> 3u) & 7u))) & 15u;
    precise vec4 t = vec4(0.0);
    precise float sum, part;
    uint tb = 0u;
    switch (op) {
#ifndef UV_STEP_HEAVY
    case UV_OP_UV: t.xy = p == 0u ? inputs.uv[0] : (p == 1u ? inputs.uv[1] : inputs.uv[2]); break;
    case UV_OP_CONST: t = uv_program_constant(first, p); break;
    case UV_OP_COLOR: t = inputs.color; break;
    case UV_OP_NORMAL: t.xyz = inputs.normal; break;
    case UV_OP_TIME: t = vec4(uv_program_time(p)); break;
    case UV_OP_VERTEX:
        // Ohne Feldindex zur Laufzeit (Scratch). Ein gescheitertes Ergebnis ist eine feste Null.
        t = p == 0u ? inputs.vertex[0] : (p == 1u ? inputs.vertex[1] : (p == 2u ? inputs.vertex[2] : inputs.vertex[3]));
        tb = ((inputs.vertex_bad >> p) & 1u) != 0u ? 15u : 0u;
        break;
    case UV_OP_ADD: t = a + b; tb = ba | bb; break;
    case UV_OP_SUB: t = a - b; tb = ba | bb; break;
    case UV_OP_MUL: t = a * b; tb = ba | bb; break;
    case UV_OP_DIV:
        tb = ba | bb;
        if (b.x == 0.0) tb |= 1u; else t.x = a.x / b.x;
        if (b.y == 0.0) tb |= 2u; else t.y = a.y / b.y;
        if (b.z == 0.0) tb |= 4u; else t.z = a.z / b.z;
        if (b.w == 0.0) tb |= 8u; else t.w = a.w / b.w;
        break;
    case UV_OP_FRAC: t = floor(a); t = a - t; tb = ba; break;
    case UV_OP_FLOOR: t = floor(a); tb = ba; break;
    case UV_OP_ABS: t = abs(a); tb = ba; break;
    case UV_OP_SIN: t = sin(a); tb = ba; break;
    case UV_OP_COS: t = cos(a); tb = ba; break;
    case UV_OP_SWIZZLE:
        for (uint k = 0u; k < 4u; k++) {
            uint pick = (p >> (3u * k)) & 7u;
            if (pick <= 3u) {
                t[k] = a[pick];
                tb |= ((ba >> pick) & 1u) << k;
            } else {
                t[k] = float(pick - 4u);
            }
        }
        break;
    case UV_OP_COMBINE:
        for (uint k = 0u; k < 4u; k++) {
            uint from = (s >> (3u * k)) & 7u;
            uint pick = (p >> (3u * k)) & 3u;
            t[k] = uv_program_get(from, r0, r1, r2, r3, r4, r5, r6, r7)[pick];
            tb |= ((bad >> (4u * from + pick)) & 1u) << k;
        }
        break;
    case UV_OP_VIEW: t.xyz = inputs.view; break;
    case UV_OP_BASIS:
        for (int k = 0; k < 3; k++) {
            sum = a.x * inputs.basis[k].x;
            part = a.y * inputs.basis[k].y;
            sum = sum + part;
            part = a.z * inputs.basis[k].z;
            t[k] = sum + part;
        }
        tb = (ba & 7u) != 0u || inputs.basis_bad ? 7u : 0u;
        break;
    case UV_OP_FROM_BASIS:
        // Gegenrichtung zu basis; Spalte 0 ist T, 1 B, 2 N (uv_program_frame). Je Komponente jeder Schritt
        // einzeln gerundet, w = 0, keine Normierung; eine ungültige Basis scheitert wie basis.
        for (int k = 0; k < 3; k++) {
            sum = a.x * inputs.basis[0][k];
            part = a.y * inputs.basis[1][k];
            sum = sum + part;
            part = a.z * inputs.basis[2][k];
            t[k] = sum + part;
        }
        tb = (ba & 7u) != 0u || inputs.basis_bad ? 7u : 0u;
        break;
    case UV_OP_NORMALIZE:
        sum = a.x * a.x;
        part = a.y * a.y;
        sum = sum + part;
        part = a.z * a.z;
        sum = sum + part;
        tb = (ba & 7u) != 0u ? 7u : 0u;
        if (sum == 0.0) {
            tb = 7u;
        } else {
            part = sqrt(sum);
            t.xyz = a.xyz / part;
        }
        break;
    case UV_OP_DOT3:
        // ((x·a + y·b) + z·c), jeder Schritt einzeln gerundet, vierfach; Bits aus den xyz beider Quellen.
        sum = a.x * b.x;
        part = a.y * b.y;
        sum = sum + part;
        part = a.z * b.z;
        sum = sum + part;
        t = vec4(sum);
        tb = ((ba | bb) & 7u) != 0u ? 15u : 0u;
        break;
    case UV_OP_CROSS:
        // (a.y·b.z − a.z·b.y, a.z·b.x − a.x·b.z, a.x·b.y − a.y·b.x, 0): beide Produkte gerundet, dann die Differenz.
        sum = a.y * b.z;
        part = a.z * b.y;
        t.x = sum - part;
        sum = a.z * b.x;
        part = a.x * b.z;
        t.y = sum - part;
        sum = a.x * b.y;
        part = a.y * b.x;
        t.z = sum - part;
        tb = (((ba | bb) & 6u) != 0u ? 1u : 0u) | (((ba | bb) & 5u) != 0u ? 2u : 0u)
           | (((ba | bb) & 3u) != 0u ? 4u : 0u);
        break;
    case UV_OP_SAMPLE: {
        // Abhängige Abtastung an a.xy mit den impliziten Ableitungen dieser Koordinate: Das Programm ist je
        // Auftrag gleich, die Abtastung läuft in jedem Bildpunkt (auch an einer nicht endlichen Koordinate, dann an
        // (0, 0) und verworfen), also in einheitlichem Ablauf. Bits aus a.xy in alle vier Komponenten.
        bool wild = uv_program_infinite(a.x) || uv_program_infinite(a.y);
        vec4 texel = uv_program_sample(p, wild ? vec2(0.0) : a.xy);
        tb = (ba & 3u) != 0u || wild ? 15u : 0u;
        t = wild ? vec4(0.0) : texel;
        break;
    }
#endif
#if defined(UV_PROCEDURAL) && !defined(UV_STEP_ORDINARY)
    // Im Schritt selbst, nicht in uv_program_step_more: Er kennt den ersten Konstantenvierer.
    case UV_OP_RAMP:
        // Nur in der Stufe 2; t aus a.x, nicht endlich oder sein Fehlerbit scheitern in allen vier Komponenten.
        if (uv_program_level >= 2u && (ba & 1u) == 0u && !uv_program_infinite(a.x)) {
            t = uv_procedural_ramp(a.x, p, first);
        } else {
            tb = 15u;
        }
        break;
    case UV_OP_NOISE: {
        // Nur in der Stufe 2 (Spezialisierungskonstante: Stufe 0/1 faltet den Schritt ganz weg).
        // Die Größe des Bildpunkts (Ableitungen von a) vor jeder Verzweigung je Bildpunkt; gelesen werden xy, mit 3D
        // xyz. Eine nicht endliche gelesene Komponente oder ihr Fehlerbit scheitern in allen vier.
        if (uv_program_level >= 2u) {
            float footprint = uv_procedural_footprint(a, p, first);
            bool three = ((p >> 20u) & 1u) != 0u;
            bool wild = (ba & (three ? 7u : 3u)) != 0u || uv_program_infinite(a.x) || uv_program_infinite(a.y)
                        || (three && uv_program_infinite(a.z));
            if (!wild) {
                t = vec4(uv_procedural_noise(a.xyz, p, first, footprint));
            } else {
                tb = 15u;
            }
        } else {
            tb = 15u;
        }
        break;
    }
    case UV_OP_PATTERN: {
        // Wie noise; gelesen werden xy, Ergebnis (out, mortar, cell, out). Die Größe des Bildpunkts vor jeder
        // Verzweigung je Bildpunkt (Bit 20 der Angabe ist 0: zwei Achsen).
        if (uv_program_level >= 2u) {
            float footprint = uv_procedural_footprint(a, p, first);
            bool wild = (ba & 3u) != 0u || uv_program_infinite(a.x) || uv_program_infinite(a.y);
            if (!wild) {
                t = uv_procedural_pattern(a.xy, p, first, footprint);
            } else {
                tb = 15u;
            }
        } else {
            tb = 15u;
        }
        break;
    }
    case UV_OP_UV_FRAME: {
        // t = a, Koordinate b.xy, Normale aus der dritten Quelle; nur in der Stufe 2. Der Rahmen (Ableitungen)
        // entsteht in uv_procedural_uv_frame vor jeder Verzweigung je Bildpunkt.
        if (uv_program_level >= 2u) {
            vec4 c = uv_program_get(s >> 6u, r0, r1, r2, r3, r4, r5, r6, r7);
            uint bc = (bad >> (4u * ((s >> 6u) & 7u))) & 15u;
            bool wild = (ba & 7u) != 0u || (bb & 3u) != 0u || (bc & 7u) != 0u || uv_program_infinite(a.x)
                        || uv_program_infinite(a.y) || uv_program_infinite(a.z) || uv_program_infinite(b.x)
                        || uv_program_infinite(b.y) || uv_program_infinite(c.x) || uv_program_infinite(c.y)
                        || uv_program_infinite(c.z);
            bool failed;
            t = uv_procedural_uv_frame(a, b, c, wild, failed);
            tb = failed ? 15u : 0u;
        } else {
            tb = 15u;
        }
        break;
    }
#endif
#ifdef UV_STEP_HEAVY
    default: tb = 15u; break;
#else
    default:
        // Schritte der Materialprogramme nur ab Stufe 1 des Interpreters; Unbekanntes: Fehler in allen Komponenten.
        if (uv_program_level != 0u) {
            uv_program_step_more(op, s, p, inputs, a, b, ba, bb, r0, r1, r2, r3, r4, r5, r6, r7, bad, t, tb);
        } else {
            tb = 15u;
        }
        break;
#endif
    }
    uv_program_set(to, t, r0, r1, r2, r3, r4, r5, r6, r7);
    bad = (bad & ~(15u << (4u * (to & 7u)))) | (tb << (4u * (to & 7u)));
}
