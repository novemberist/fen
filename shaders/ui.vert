#version 450

// Zeichenliste der Oberfläche (src/render/ui_draw.f90, Exemplare aus src/render/ui_shapes.f90): ein Exemplar je
// Form, aufgespannt als festes Viereck aus sechs Eckpunkten (zwei Dreiecke). Längen kommen in der Einheit der
// Oberfläche, mit FLAG_PIXELS in Bildpunkten des Ziels, mit FLAG_CANVAS in der 720 hohen Zeichenfläche. Zeichen: Ecken
// wählen, dieselbe Rechnung zum Bildraum, die Texturkoordinate je Ecke. Alle anderen Formen rechnet der
// Fragment-Shader in Bildpunkten nach gl_FragCoord; hier werden ihre Maße in Bildpunkte umgerechnet, Rechtecke
// wahlweise auf ganze Bildpunkte gerundet und das Viereck um den Saum der Kante, den Schatten oder die halbe Breite
// der Strecke vergrößert (und auf den Ausschnitt beschnitten).

layout(location = 0) in vec4 in_geometry;
layout(location = 1) in vec4 in_source;
layout(location = 2) in vec4 in_extra;
layout(location = 3) in vec4 in_clip;
layout(location = 4) in vec4 in_fill;
layout(location = 5) in vec4 in_border;
layout(location = 6) in vec4 in_params;

layout(set = 1, binding = 0) uniform Canvas {
    vec4 size; // xy: Breite und Höhe der Zeichenfläche in Einheiten, zw: Breite und Höhe des Ziels in Bildpunkten
    vec4 shift; // xy: Bildlauf in Einheiten, z: Abschnitt hat einen Rollbereich
    vec4 clip; // Schnitt der Rollbereiche: linke obere und rechte untere Ecke in Einheiten
} canvas;

layout(location = 0) out vec2 out_uv;
layout(location = 1) flat out vec4 out_geometry; // Bildpunkte: Rechteck x0, y0, x1, y1 oder Strecke, Dreieck
layout(location = 2) flat out vec4 out_source;
layout(location = 3) flat out vec4 out_extra;
layout(location = 4) flat out vec4 out_clip; // Bildpunkte: x0, y0, x1, y1
layout(location = 5) flat out vec4 out_fill;
layout(location = 6) flat out vec4 out_border;
layout(location = 7) flat out vec4 out_params; // Rand, Maß der Form (beide Bildpunkte), Art, Merkmale
layout(location = 8) flat out vec4 out_more; // Rechteck: Verlauf (Anteil oben, Anteil unten, Zeilen in Bildpunkten, frei)

// Arten und Merkmale wie SHAPE_* und FLAG_* in src/render/ui_shapes.f90.
const uint SHAPE_RECT = 1u;
const uint SHAPE_SHADOW = 2u;
const uint SHAPE_SLICE = 4u;
const uint SHAPE_GLYPH = 5u;
const uint SHAPE_PICTURE_GLYPH = 6u;
const uint SHAPE_LINE = 7u;
const uint SHAPE_TRIANGLE = 8u;
const uint SHAPE_SYMBOL = 9u;
const uint SHAPE_SIDES = 10u;
const uint SHAPE_CORNERS = 11u;
const uint SHAPE_FORM = 12u;
const uint FLAG_PIXELS = 16u;
const uint FLAG_SNAP = 32u;
// Zeichen um 90° gedreht; die Ecken des Exemplars werden umgeordnet, die Texturkoordinaten bleiben an ihren Ecken.
const uint FLAG_ROTATE_CCW = 1024u;
const uint FLAG_ROTATE_CW = 2048u;
// ui2e: Längen in der 720 hohen Zeichenfläche, auch wenn die Oberfläche in dp oder Bildpunkten rechnet.
const uint FLAG_CANVAS = 4096u;

// Ecken der beiden Dreiecke: links oben, rechts oben, rechts unten, links oben, rechts unten, links unten.
const vec2 CORNERS[6] = vec2[](vec2(0.0, 0.0), vec2(1.0, 0.0), vec2(1.0, 1.0), vec2(0.0, 0.0), vec2(1.0, 1.0),
                               vec2(0.0, 1.0));

void main() {
    uint code = uint(in_params.z + 0.5);
    uint shape = code & 15u;
    bool pixels = (code & FLAG_PIXELS) != 0u;
    bool canvas_units = (code & FLAG_CANVAS) != 0u;
    // Bildpunkte je Einheit; die Zeichenfläche hat in beiden Richtungen dasselbe Maß.
    float scale = pixels ? 1.0 : (canvas_units ? canvas.size.w / 720.0 : canvas.size.w / canvas.size.y);
    // Größe des Ziels in den Einheiten dieses Exemplars (für Zeichen, die die Ecken wählen statt sie zu rechnen).
    vec2 extent = pixels ? canvas.size.zw : (canvas_units ? vec2(720.0 * canvas.size.z / canvas.size.w, 720.0) : canvas.size.xy);
    vec2 corner = CORNERS[gl_VertexIndex];

    out_clip = vec4(-1.0e9, -1.0e9, 1.0e9, 1.0e9);
    if (in_clip.z > 0.0 && in_clip.w > 0.0) out_clip = vec4(in_clip.xy, in_clip.xy + in_clip.zw) * scale;
    vec4 placed = in_geometry;
    if (canvas.shift.z > 0.0) {
        // Der Rollversatz gilt für den ganzen Abschnitt, auch für Zeichnungen in Bildpunkten.
        vec2 move = canvas.shift.xy * (canvas.size.w / canvas.size.y);
        placed += vec4(move, move) / scale;
        out_clip += vec4(move, move);
        vec4 area = canvas.clip * (canvas.size.w / canvas.size.y);
        out_clip = vec4(max(out_clip.xy, area.xy), min(out_clip.zw, area.zw));
    }
    out_fill = in_fill;
    out_border = in_border;
    out_source = in_source;
    // Kante eines Rechtecks (ui.frag): (oben, unten, Breite in dp, frei); die Breite wird zu Bildpunkten. Dasselbe gilt
    // für die Breite der Fase (SHAPE_SIDES) und die Einrückung einer kleinen Form (SHAPE_FORM).
    if (shape == SHAPE_RECT || shape == SHAPE_SIDES || shape == SHAPE_FORM) out_source.z = in_source.z * scale;
    // Verlauf eines Rechtecks in den freien Plätzen: Anteil oben, Anteil unten, Zeilen (dp zu Bildpunkten).
    out_more = vec4(0.0);
    if (shape == SHAPE_RECT) out_more = vec4(in_source.w, in_params.y, in_params.w * scale, 0.0);
    out_extra = in_extra;
    out_uv = vec2(0.0);

    if (shape == SHAPE_GLYPH || shape == SHAPE_PICTURE_GLYPH || shape == SHAPE_SYMBOL) {
        // Ecke wählen, nicht rechnen. Symbole gehen denselben Weg, ihre Textur ist der Symbolatlas.
        // Bei einem gedrehten Zeichen liegen die Ecken des umschließenden Rechtecks anders; die Texturkoordinate
        // bleibt an der Ecke des Zeichens selbst (der Atlas wird also um 90° gedreht abgetastet).
        vec2 lattice = corner;
        if ((code & FLAG_ROTATE_CCW) != 0u) lattice = vec2(corner.y, 1.0 - corner.x);
        else if ((code & FLAG_ROTATE_CW) != 0u) lattice = vec2(1.0 - corner.y, corner.x);
        // Symbole 1:1: Das Viereck hat genau die Rastergröße des Atlaseintrags (in_extra.w, Bildpunkte) und liegt
        // mittig im Rechteck auf ganzen Bildpunkten. Sonst streckte ein Kasten, der größer ist als die Rastergröße, das
        // Symbol weich, und eine Bruchteil-Lage verteilte jede Kante auf zwei Bildpunkte.
        if (shape == SHAPE_SYMBOL && in_extra.w > 0.0) {
            vec2 middle = 0.5 * (placed.xy + placed.zw) * scale;
            vec2 origin = floor(middle - 0.5 * in_extra.w + 0.5);
            placed = vec4(origin, origin + in_extra.w) / scale;
        }
        vec2 position = vec2(lattice.x < 0.5 ? placed.x : placed.z, lattice.y < 0.5 ? placed.y : placed.w);
        out_uv = vec2(corner.x < 0.5 ? in_source.x : in_source.z, corner.y < 0.5 ? in_source.y : in_source.w);
        vec2 normalized = position / extent;
        gl_Position = vec4(normalized.x * 2.0 - 1.0, 1.0 - normalized.y * 2.0, 0.0, 1.0);
        out_geometry = placed * scale;
        out_params = vec4(0.0, 0.0, float(shape), float(code));
        return;
    }

    vec4 geometry = placed * scale;
    float border = in_params.x * scale;
    float measure = in_params.y * scale;
    // Strichstärke einer kleinen Form: ohne Angabe ein Bildpunkt (dp), der Haken anderthalb.
    if (shape == SHAPE_FORM) measure = (in_params.y > 0.0 ? in_params.y : (in_source.x > 4.5 ? 1.5 : 1.0)) * scale;
    vec4 bounds;
    float margin = 1.0;
    if (shape == SHAPE_LINE) {
        bounds = vec4(min(geometry.xy, geometry.zw), max(geometry.xy, geometry.zw));
        margin += 0.5 * max(measure, 1.0);
    } else if (shape == SHAPE_TRIANGLE) {
        vec2 third = in_source.xy * scale;
        if (canvas.shift.z > 0.0) third += canvas.shift.xy * (canvas.size.w / canvas.size.y);
        out_source = vec4(third, 0.0, 0.0);
        bounds = vec4(min(min(geometry.xy, geometry.zw), third), max(max(geometry.xy, geometry.zw), third));
    } else {
        if ((code & FLAG_SNAP) != 0u) {
            // Kanten auf ganze Bildpunkte; ein Rand bleibt mindestens einen Bildpunkt breit.
            geometry = floor(geometry + 0.5);
            if (border > 0.0) border = max(1.0, floor(border + 0.5));
        }
        bounds = geometry;
        if (shape == SHAPE_SLICE) {
            // Ränder der Quelle bleiben Bildpunkte der Quelle; das Maß wird Bildpunkte des Ziels je Bildpunkt der Quelle.
            measure = in_params.y * scale;
        } else {
            out_extra = in_extra * scale;
        }
        if (shape == SHAPE_SHADOW) margin += 1.5 * measure;
    }
    vec2 low = max(bounds.xy - margin, out_clip.xy);
    vec2 high = min(bounds.zw + margin, out_clip.zw);
    high = max(high, low);
    vec2 position = mix(low, high, corner);
    vec2 normalized = position / canvas.size.zw;
    gl_Position = vec4(normalized.x * 2.0 - 1.0, 1.0 - normalized.y * 2.0, 0.0, 1.0);
    out_geometry = geometry;
    out_params = vec4(border, measure, float(shape), float(code));
}
