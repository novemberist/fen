#version 450

// Formen der Zeichenliste (shaders/ui.vert, src/render/ui_shapes.f90). Alles außer Zeichen rechnet in Bildpunkten nach
// gl_FragCoord (Mitte des Bildpunkts) als Abstand zur Kante: Die Kante ist auf einen Bildpunkt geglättet, ohne
// Mehrfachabtastung. Ein Rand liegt innen (wie border-box), seine Breite ist der zweite Abstand. Ausschnitte deckt der
// Shader anteilig, statt sie über den Scissor zu schneiden. Ausgabe mit gerader Deckkraft wie die Textschicht.

layout(location = 0) in vec2 in_uv;
layout(location = 1) flat in vec4 in_geometry;
layout(location = 2) flat in vec4 in_source;
layout(location = 3) flat in vec4 in_extra;
layout(location = 4) flat in vec4 in_clip;
layout(location = 5) flat in vec4 in_fill;
layout(location = 6) flat in vec4 in_border;
layout(location = 7) flat in vec4 in_params;
layout(location = 8) flat in vec4 in_more;

layout(location = 0) out vec4 out_color;

// Schriftatlas, Bild oder 9-Slice-Quelle; für Formen ohne Bild irgendeine Textur.
layout(set = 2, binding = 0) uniform sampler2D image;

const uint SHAPE_RECT = 1u;
const uint SHAPE_SHADOW = 2u;
const uint SHAPE_IMAGE = 3u;
const uint SHAPE_SLICE = 4u;
const uint SHAPE_GLYPH = 5u;
const uint SHAPE_PICTURE_GLYPH = 6u;
const uint SHAPE_LINE = 7u;
const uint SHAPE_TRIANGLE = 8u;
const uint SHAPE_SYMBOL = 9u;
const uint SHAPE_SIDES = 10u;
const uint SHAPE_CORNERS = 11u;
const uint SHAPE_FORM = 12u;
const uint FLAG_CLAMP = 64u;
const uint FLAG_COLORED = 128u;
// Stem-Darkening je Textfarbe: Die Seite trägt die ungedunkelte Deckung im roten Kanal und die
// gedunkelte im Alpha; in_extra.x ist die Stärke (1 dunkle Tinte, ein Drittel helle; type_faces%darken_strength).
const uint FLAG_DARKENED = 256u;
// Zeichen einer SDF-Schrift; in_extra.x ist die Reichweite in Texeln, .y das Gewicht in Texeln.
const uint FLAG_SDF = 512u;

#include "sdf_glyph.glsl"

// Deckung eines Bildpunkts an einer Kante im Abstand d (positiv außen).
float coverage(float d) {
    return clamp(0.5 - d, 0.0, 1.0);
}

// Abstand zum Rechteck x0, y0, x1, y1 mit den Eckradien links oben, rechts oben, rechts unten, links unten.
float round_rect(vec2 p, vec4 rect, vec4 radii) {
    vec2 center = 0.5 * (rect.xy + rect.zw);
    vec2 half_size = 0.5 * (rect.zw - rect.xy);
    vec2 q = p - center;
    float r = q.x < 0.0 ? (q.y < 0.0 ? radii.x : radii.w) : (q.y < 0.0 ? radii.y : radii.z);
    r = clamp(r, 0.0, min(half_size.x, half_size.y));
    vec2 e = abs(q) - half_size + r;
    return min(max(e.x, e.y), 0.0) + length(max(e, 0.0)) - r;
}

// Anteil des Bildpunkts im Ausschnitt.
float clip_cover(vec2 p, vec4 clip) {
    vec2 span = clamp(min(p + 0.5, clip.zw) - max(p - 0.5, clip.xy), 0.0, 1.0);
    return span.x * span.y;
}

// Füllung mit Rand darüber: Der Ring zwischen äußerer Kante und der um width nach innen gerückten trägt den Rand.
vec4 layered(vec4 fill, vec4 border, float d, float width) {
    float outer = coverage(d);
    if (width <= 0.0) return vec4(fill.rgb, fill.a * outer);
    float inner = coverage(d + width);
    float fill_alpha = fill.a * inner;
    float border_alpha = border.a * (outer - inner);
    float alpha = fill_alpha + border_alpha;
    vec3 rgb = alpha > 0.0 ? (fill.rgb * fill_alpha + border.rgb * border_alpha) / alpha : fill.rgb;
    return vec4(rgb, alpha);
}

// Fehlerfunktion nach Abramowitz und Stegun 7.1.27 (Fehler unter 5e-4), für den weichen Schatten.
float erf_approx(float x) {
    float s = sign(x);
    float a = abs(x);
    float t = 1.0 + (0.278393 + (0.230389 + 0.078108 * (a * a)) * a) * a;
    t *= t;
    return s - s / (t * t);
}

// Abstand zu einem Dreieck (Inigo Quilez, „2D distance functions“), negativ innen, für beide Umlaufsinne.
float triangle_distance(vec2 p, vec2 p0, vec2 p1, vec2 p2) {
    vec2 e0 = p1 - p0, e1 = p2 - p1, e2 = p0 - p2;
    vec2 v0 = p - p0, v1 = p - p1, v2 = p - p2;
    vec2 pq0 = v0 - e0 * clamp(dot(v0, e0) / max(dot(e0, e0), 1e-12), 0.0, 1.0);
    vec2 pq1 = v1 - e1 * clamp(dot(v1, e1) / max(dot(e1, e1), 1e-12), 0.0, 1.0);
    vec2 pq2 = v2 - e2 * clamp(dot(v2, e2) / max(dot(e2, e2), 1e-12), 0.0, 1.0);
    float s = sign(e0.x * e2.y - e0.y * e2.x);
    vec2 d = min(min(vec2(dot(pq0, pq0), s * (v0.x * e0.y - v0.y * e0.x)),
                     vec2(dot(pq1, pq1), s * (v1.x * e1.y - v1.y * e1.x))),
                 vec2(dot(pq2, pq2), s * (v2.x * e2.y - v2.y * e2.x)));
    return -sqrt(d.x) * sign(d.y);
}

// Ausschnitt der Quelle in Bildpunkten; Breite 0: das ganze Bild.
vec4 source_region(vec2 size) {
    return (in_source.z > 0.0 && in_source.w > 0.0) ? in_source : vec4(0.0, 0.0, size);
}

// Liest die Quelle an der Stelle src (Bildpunkte ab Ursprung des Ausschnitts) mit rate Bildpunkten der Quelle je
// Bildpunkt des Ziels; die Abtastung bleibt in den äußersten Texelmitten des Teils part (x0, y0, x1, y1 ab Ursprung
// des Ausschnitts), damit keine Nachbarn hereinscheinen.
vec4 sample_region(vec4 region, vec2 size, vec2 src, vec2 rate, vec4 part) {
    vec2 half_texel = min(vec2(0.5), (part.zw - part.xy) * 0.5);
    vec2 low = (region.xy + part.xy + half_texel) / size;
    vec2 high = (region.xy + part.zw - half_texel) / size;
    vec2 uv = clamp((region.xy + src) / size, low, high);
    return textureGrad(image, uv, vec2(rate.x / size.x, 0.0), vec2(0.0, rate.y / size.y));
}

// Eine Richtung der 9-Slice-Abbildung: x ab Kante des Ziels, extent Größe im Ziel, near und far die Ränder der Quelle,
// scale Bildpunkte des Ziels je Bildpunkt der Quelle, source Größe des Ausschnitts. Liefert die Stelle in der Quelle,
// rate die Bildpunkte der Quelle je Bildpunkt des Ziels, low und high den Teil der Quelle (Rand oder Mitte).
float slice_axis(float x, float extent, float near, float far, float scale, float source, out float rate,
                 out float low, out float high) {
    float near_target = near * scale;
    float far_target = far * scale;
    // Passen die Ränder nicht ins Ziel, werden beide im selben Maß kleiner.
    if (near_target + far_target > extent && near_target + far_target > 0.0) {
        float shrink = extent / (near_target + far_target);
        near_target *= shrink;
        far_target *= shrink;
    }
    if (x < near_target) {
        rate = near / max(near_target, 1e-6);
        low = 0.0;
        high = near;
        return x * rate;
    }
    if (x > extent - far_target) {
        rate = far / max(far_target, 1e-6);
        low = source - far;
        high = source;
        return source - (extent - x) * rate;
    }
    rate = (source - near - far) / max(extent - near_target - far_target, 1e-6);
    low = near;
    high = source - far;
    return near + (x - near_target) * rate;
}


// sRGB-Übertragungsfunktion (Verlauf der Füllung: der Faktor gilt für die dargestellte Helligkeit).
vec3 to_srgb(vec3 c) {
    vec3 low = c * 12.92;
    vec3 high = 1.055 * pow(max(c, vec3(0.0)), vec3(1.0 / 2.4)) - 0.055;
    return mix(low, high, step(vec3(0.0031308), c));
}

vec3 from_srgb(vec3 s) {
    vec3 low = s / 12.92;
    vec3 high = pow((max(s, vec3(0.0)) + 0.055) / 1.055, vec3(2.4));
    return mix(low, high, step(vec3(0.04045), s));
}

// Abstand eines Punkts zur Strecke a-b (für den Haken).
float segment_distance(vec2 p, vec2 a, vec2 b) {
    vec2 ba = b - a;
    vec2 pa = p - a;
    return length(pa - ba * clamp(dot(pa, ba) / max(dot(ba, ba), 1e-12), 0.0, 1.0));
}

// Kleine Form am Punkt u in Bildpunkten ab der linken oberen Ecke der Box size: Abstand zur Kante, negativ innen.
// kind 1 bis 4: Dreieck mit der Spitze links, rechts, unten, oben (Spitze um inset eingerückt, Grundlinie am Rand der
// Box); 5: Haken aus zwei Strecken mit Strichstärke stroke.
float form_distance(int kind, vec2 u, vec2 size, float inset, float stroke) {
    if (kind == 5) {
        vec2 a = vec2(0.06, 0.50) * size;
        vec2 b = vec2(0.32, 0.93) * size;
        vec2 c = vec2(0.94, 0.07) * size;
        return min(segment_distance(u, a, b), segment_distance(u, b, c)) - 0.5 * stroke;
    }
    // Grundform ist die Spitze links: x ab der Spitze (axis), y quer (across); die anderen Richtungen spiegeln.
    float axis, across, length_axis, length_across;
    if (kind == 1) { axis = u.x; across = u.y; length_axis = size.x; length_across = size.y; }
    else if (kind == 2) { axis = size.x - u.x; across = u.y; length_axis = size.x; length_across = size.y; }
    else if (kind == 3) { axis = size.y - u.y; across = u.x; length_axis = size.y; length_across = size.x; }
    else { axis = u.y; across = u.x; length_axis = size.y; length_across = size.x; }
    return triangle_distance(vec2(axis, across), vec2(inset, 0.5 * length_across), vec2(length_axis, 0.0),
                             vec2(length_axis, length_across));
}

void main() {
    vec2 p = gl_FragCoord.xy;
    uint shape = uint(in_params.z + 0.5);
    uint code = uint(in_params.w + 0.5);
    // Ableitungen vor dem ersten discard, damit sie für SDF-Zeichen am Rand eines Ausschnitts bestimmt bleiben.
    vec2 uv_dx = dFdx(in_uv);
    vec2 uv_dy = dFdy(in_uv);
    float clipped = clip_cover(p, in_clip);
    if (clipped <= 0.0) discard;
    vec4 color;
#ifdef PREMULTIPLIED
    bool premultiplied = false;
#endif
    if (shape == SHAPE_GLYPH && (code & FLAG_SDF) != 0u) {
        // in_extra.z ist die Art des Effekts (0 Füllung, 1 Schatten, 2 Leuchten), .w sein Maß in Texeln.
        if (in_extra.z > 1.5) {
            float coverage = sdf_effect_coverage(image, in_uv, uv_dx, uv_dy, in_extra.x, in_extra.y, 0.0, in_extra.w);
            color = vec4(in_fill.rgb, in_fill.a * coverage);
        } else if (in_extra.z > 0.5) {
            float coverage = sdf_effect_coverage(image, in_uv, uv_dx, uv_dy, in_extra.x, in_extra.y, in_extra.w, 0.0);
            color = vec4(in_fill.rgb, in_fill.a * coverage);
        } else {
            float coverage = sdf_coverage(image, in_uv, uv_dx, uv_dy, in_extra.x, in_extra.y);
            // Umriss: eine zweite, um in_extra.w Texel nach außen gerückte Schwelle; der Ring dazwischen trägt die
            // Randfarbe, die Füllung bleibt wie sie ist (Randfarbe ist bei Zeichen sonst frei).
            if (in_extra.w > 0.0) {
                float outer = sdf_coverage(image, in_uv, uv_dx, uv_dy, in_extra.x, in_extra.y + in_extra.w);
                float fill_alpha = in_fill.a * coverage;
                float border_alpha = in_border.a * max(outer - coverage, 0.0);
                float alpha = fill_alpha + border_alpha;
                vec3 rgb = alpha > 0.0 ? (in_fill.rgb * fill_alpha + in_border.rgb * border_alpha) / alpha
                                       : in_fill.rgb;
                color = vec4(rgb, alpha);
            } else {
                color = vec4(in_fill.rgb, in_fill.a * coverage);
            }
        }
    } else if (shape == SHAPE_GLYPH || shape == SHAPE_PICTURE_GLYPH) {
        vec4 sampled;
        if ((code & FLAG_CLAMP) != 0u) {
            // Geklemmte Bitmapschrift: nur Stufe null, innerhalb der Texelmitten des Zeichens.
            vec2 extent = vec2(textureSize(image, 0));
            vec2 origin = max(in_extra.xy, vec2(0.0));
            vec2 end = min(in_extra.xy + in_extra.zw, extent);
            if (any(lessThanEqual(end, origin))) discard;
            vec2 half_texel = min(vec2(0.5), (end - origin) * 0.5);
            sampled = textureLod(image, clamp(in_uv, (origin + half_texel) / extent, (end - half_texel) / extent), 0.0);
        } else {
            sampled = texture(image, in_uv);
        }
        float coverage = sampled.a;
        if ((code & FLAG_DARKENED) != 0u) coverage = mix(sampled.r, sampled.a, clamp(in_extra.x, 0.0, 1.0));
        color = shape == SHAPE_PICTURE_GLYPH ? sampled * in_fill : vec4(in_fill.rgb, in_fill.a * coverage);
    } else if (shape == SHAPE_SYMBOL) {
        // Einfarbige Symbole werden mit der Füllfarbe getönt; mehrfarbige tragen ihre Farben selbst und werden mit ihr
        // multipliziert (weiß lässt sie unverändert).
        // Eine Tönung mit einem Kanal über 1 wirkt nur auf mehrfarbige Symbole als Aufhellen; ein einfarbiges nimmt den
        // Farbton, auf den hellsten Kanal 1 bezogen. Tönungen bis 1 bleiben unverändert.
        // Einfarbige Symbole tragen ihre Deckung je Stufe (rot voll, grün 70 %, blau 40 %, alpha die einfarbige Fassung;
        // src/assets/symbol_pages.f90); in_extra.xy sind die Deckkräfte der beiden schwächeren Stufen aus dem Thema,
        // in_extra.z > 0,5 nimmt die einfarbige Fassung (volle Akzentfläche). Ein Symbol nur mit voller Stufe hat
        // grün und blau 0 und bleibt, wie es war.
        vec4 sampled = texture(image, in_uv);
        vec3 tint = in_fill.rgb / max(1.0, max(in_fill.r, max(in_fill.g, in_fill.b)));
        float staged = in_extra.z > 0.5 ? sampled.a
                                        : clamp(sampled.r + sampled.g * in_extra.x + sampled.b * in_extra.y, 0.0, 1.0);
        color = (code & FLAG_COLORED) != 0u ? sampled * in_fill : vec4(tint, in_fill.a * staged);
        // Schattenton: in_border = (shade-mid, shade-low, Maske, 0), gesetzt nur im hellen Thema
        // für eine dunkle Tönung (ui_shapes.f90, emit_symbol). Kanäle mit Maske (Bit 1 grün, Bit 2 blau) decken dann
        // voll in der um ihren Faktor abgedunkelten Tönung; Kanten mischen sich als gewichtetes Mittel der Deckungen.
        // Sonst ist in_border 0 und der Ausdruck oben bleibt allein (dunkles Thema).
        if ((code & FLAG_COLORED) == 0u && in_extra.z < 0.5 && in_border.z > 0.5) {
            uint mask = uint(in_border.z + 0.5);
            float gs = (mask & 1u) != 0u ? sampled.g : 0.0;
            float bs = (mask & 2u) != 0u ? sampled.b : 0.0;
            float plain = sampled.r + (sampled.g - gs) * in_extra.x + (sampled.b - bs) * in_extra.y;
            float a = plain + gs + bs;
            float w = plain + gs * in_border.x + bs * in_border.y;
            color = vec4(tint * (w / max(a, 1e-6)), in_fill.a * clamp(a, 0.0, 1.0));
        }
    } else if (shape == SHAPE_RECT) {
        float d = round_rect(p, in_geometry, in_extra);
        color = layered(in_fill, in_border, d, in_params.x);
        // Verlauf der Füllung: in_more = (Anteil oben, Anteil unten, Zeilen in Bildpunkten, frei). Die Zeile r zählt
        // ganze Bildpunktzeilen ab der inneren Oberkante; der Anteil läuft über rows Zeilen von oben nach unten (rows 0:
        // über die ganze innere Höhe) und bleibt danach beim unteren Wert. Der Faktor 1 + Anteil gilt für die
        // dargestellte (sRGB-)Helligkeit; der Rand bleibt, wie er ist.
        if (in_more.x != 0.0 || in_more.y != 0.0) {
            float top_edge = in_geometry.y + in_params.x;
            float inner = max((in_geometry.w - in_params.x) - top_edge, 1.0);
            float rows = in_more.z > 0.0 ? in_more.z : inner;
            float row = floor(p.y - top_edge);
            float t = rows > 1.0 ? clamp(row / (rows - 1.0), 0.0, 1.0) : 0.0;
            float factor = 1.0 + mix(in_more.x, in_more.y, t);
            vec3 shaded = from_srgb(clamp(to_srgb(color.rgb) * factor, 0.0, 1.0));
            color.rgb = mix(color.rgb, shaded, coverage(d + in_params.x));
        }
        // Kante (Thema „Tiefe“): in_source = (Anteil oben, Anteil unten, Breite in Bildpunkten, frei). Ein positiver
        // Anteil mischt die Füllung Richtung Weiß (Lichtkante), ein negativer Richtung Schwarz (Schattenkante); die
        // Bänder liegen innerhalb der Füllung, also hinter dem Rand, und folgen der runden Form über die Deckung.
        float edge_width = in_source.z;
        if (edge_width > 0.0 && (in_source.x != 0.0 || in_source.y != 0.0)) {
            float inside = coverage(d + in_params.x);
            // Das Band liegt ganz innerhalb der Füllung und ist edge_width Bildpunkte breit (bei Skalierung 2 also
            // zwei); der halbe Bildpunkt am inneren Ende gibt die glatte Kante.
            float top = clamp(edge_width + 0.5 - (p.y - (in_geometry.y + in_params.x)), 0.0, 1.0);
            float bottom = clamp(edge_width + 0.5 - ((in_geometry.w - in_params.x) - p.y), 0.0, 1.0);
            float amount = clamp((in_source.x * top + in_source.y * bottom) * inside, -1.0, 1.0);
            if (amount > 0.0) color.rgb = mix(color.rgb, vec3(1.0), amount);
            else if (amount < 0.0) color.rgb = mix(color.rgb, vec3(0.0), -amount);
        }
    } else if (shape == SHAPE_SIDES) {
        // Fase: Bänder links und rechts innerhalb der Füllung, Anteil Richtung Weiß (positiv) oder Schwarz (negativ)
        // wie die Kante oben und unten; in_source = (Anteil links, Anteil rechts, Breite in Bildpunkten, frei).
        float d = round_rect(p, in_geometry, in_extra);
        float inside = coverage(d + in_params.x);
        float left = clamp(in_source.z + 0.5 - (p.x - (in_geometry.x + in_params.x)), 0.0, 1.0);
        float right = clamp(in_source.z + 0.5 - ((in_geometry.z - in_params.x) - p.x), 0.0, 1.0);
        float amount = clamp((in_source.x * left + in_source.y * right) * inside, -1.0, 1.0);
        color = vec4(amount > 0.0 ? vec3(1.0) : vec3(0.0), abs(amount));
    } else if (shape == SHAPE_CORNERS) {
        // Eckwinkel: vier Winkel an den Ecken des Rechtecks; Länge in_params.y, Stärke in_params.x (beide
        // Bildpunkte). Ein Winkel ist ein waagerechter und ein senkrechter Arm; die Länge ist höchstens die halbe kurze
        // Seite, die Stärke höchstens die Länge.
        vec2 size = in_geometry.zw - in_geometry.xy;
        float arm = min(in_params.y, 0.5 * min(size.x, size.y));
        float stroke = min(in_params.x, arm);
        vec2 q = min(p - in_geometry.xy, in_geometry.zw - p);
        float horizontal = clamp(stroke - q.y + 0.5, 0.0, 1.0) * clamp(arm - q.x + 0.5, 0.0, 1.0);
        float vertical = clamp(stroke - q.x + 0.5, 0.0, 1.0) * clamp(arm - q.y + 0.5, 0.0, 1.0);
        float rect_cover = coverage(round_rect(p, in_geometry, vec4(0.0)));
        color = vec4(in_fill.rgb, in_fill.a * max(horizontal, vertical) * rect_cover);
    } else if (shape == SHAPE_FORM) {
        // Kleine Form: 8 mal 8 Abtastungen je Bildpunkt aus dem Abstandsfeld; Umriss (Merkmal 1) ist ein Ring
        // der Strichstärke nach innen, hart (Merkmal 2) macht den Bildpunkt ganz oder gar nicht (Deckung ab 50 %).
        vec2 size = in_geometry.zw - in_geometry.xy;
        int kind = int(in_source.x + 0.5);
        uint flags = uint(in_source.y + 0.5);
        bool outline = (flags & 1u) != 0u;
        vec2 corner = p - 0.5 - in_geometry.xy;
        float covered = 0.0;
        for (int j = 0; j < 8; ++j) {
            for (int i = 0; i < 8; ++i) {
                vec2 u = corner + (vec2(float(i), float(j)) + 0.5) * 0.125;
                float f = form_distance(kind, u, size, in_source.z, in_params.y);
                bool hit = kind == 5 ? f < 0.0 : (outline ? (f < 0.0 && f >= -in_params.y) : f < 0.0);
                covered += hit ? 1.0 : 0.0;
            }
        }
        covered /= 64.0;
        if ((flags & 2u) != 0u) covered = covered >= 0.5 ? 1.0 : 0.0;
        color = vec4(in_fill.rgb, in_fill.a * covered);
    } else if (shape == SHAPE_SHADOW) {
        float d = round_rect(p, in_geometry, in_extra);
        float sigma = 0.5 * in_params.y;
        float shade = sigma > 0.0 ? 0.5 - 0.5 * erf_approx(d / (sigma * 1.41421356)) : coverage(d);
        color = vec4(in_fill.rgb, in_fill.a * shade);
    } else if (shape == SHAPE_IMAGE || shape == SHAPE_SLICE) {
        vec2 size = vec2(textureSize(image, 0));
        vec4 region = source_region(size);
        vec2 extent = max(in_geometry.zw - in_geometry.xy, vec2(1e-6));
        vec2 local = p - in_geometry.xy;
        vec2 src;
        vec2 rate;
        vec4 part = vec4(0.0, 0.0, region.zw);
        float d;
        if (shape == SHAPE_IMAGE) {
            rate = region.zw / extent;
            src = local * rate;
            d = round_rect(p, in_geometry, in_extra);
        } else {
            src.x = slice_axis(local.x, extent.x, in_extra.x, in_extra.z, in_params.y, region.z, rate.x, part.x, part.z);
            src.y = slice_axis(local.y, extent.y, in_extra.y, in_extra.w, in_params.y, region.w, rate.y, part.y, part.w);
            d = round_rect(p, in_geometry, vec4(0.0));
        }
#ifdef PREMULTIPLIED
        // Bild einer Bühne: Der Texel ist vormultipliziert; Füllfarbe, Kante und Ausschnitt nehmen Farbe und
        // Deckung gleich mal (ein Rand wird hier nicht gezeichnet).
        vec4 texel = sample_region(region, size, src, rate, part);
        color = vec4(texel.rgb * in_fill.rgb, texel.a) * (in_fill.a * coverage(d));
        premultiplied = true;
#else
        color = layered(sample_region(region, size, src, rate, part) * in_fill, in_border, d, in_params.x);
#endif
    } else if (shape == SHAPE_LINE) {
        vec2 a = in_geometry.xy;
        vec2 ba = in_geometry.zw - a;
        vec2 pa = p - a;
        float h = clamp(dot(pa, ba) / max(dot(ba, ba), 1e-12), 0.0, 1.0);
        // Dünner als ein Bildpunkt: einen breit und entsprechend blasser, sonst flimmert die Linie.
        float width = in_params.y;
        float d = length(pa - ba * h) - 0.5 * max(width, 1.0);
        color = vec4(in_fill.rgb, in_fill.a * coverage(d) * min(width, 1.0));
    } else if (shape == SHAPE_TRIANGLE) {
        vec2 p0 = in_geometry.xy, p1 = in_geometry.zw, p2 = in_source.xy;
        float area = (p1.x - p0.x) * (p2.y - p0.y) - (p1.y - p0.y) * (p2.x - p0.x);
        if (abs(area) < 1e-6) discard;
        color = layered(in_fill, in_border, triangle_distance(p, p0, p1, p2), in_params.x);
    } else {
        discard;
    }
#ifdef PREMULTIPLIED
    // Die Pipeline mischt vormultipliziert (ONE, ONE_MINUS_SRC_ALPHA); alle übrigen Formen des Kastens werden
    // es hier. Farbe ohne Deckung (Licht über leerem Grund) addiert sich und wird nicht verworfen.
    if (!premultiplied) color.rgb *= color.a;
    color *= clipped;
    if (color.a <= 0.0 && max(color.r, max(color.g, color.b)) <= 0.0) discard;
    out_color = color;
#else
    color.a *= clipped;
    if (color.a <= 0.0) discard;
    out_color = color;
#endif
}
