// Was ein Modell je Eckpunkt über das feste Layout hinaus mitbringt, gelesen über die Nummer des Eckpunkts:
// Eckpunktfarben und Verformungen (Morph-Targets). Eingebunden von mesh.vert und shadow.vert; angelegt in
// src/render/meshes.f90 (upload_mesh), gebunden und eingestellt vom Renderer je Zeichenauftrag.

// Erst, wenn das Modell Farben hat, eine je Eckpunkt; dann, wenn es eine Lichtkarte hat, je Eckpunkt die zweite
// Texturkoordinate; dann je Verformung und Eckpunkt zwei Vierer: um wie viel sich Ort und Normale bei vollem
// Gewicht ändern. Optional folgen Tangenten und ihre Morph-Deltas (vertex_tangent), danach je Eckpunkt drei Vierer
// mit den Texturkoordinaten der Materialkarten (map_uvs), dann je Eckpunkt drei Vierer mit den Eingaben der
// UV-Programme (program_inputs), zuletzt je Eckpunkt vier Vierer mit den rohen Attributen _MP_0.._MP_3.
// Modelle ohne all das binden einen leeren Buffer.
layout(std430, set = 0, binding = 1) readonly buffer Extras {
    vec4 value[];
} extras;

layout(set = 1, binding = 1) uniform Morph {
    // x: 1 mit Eckpunktfarben, dazu 2 mit UV1, 4 mit Tangenten, 8 mit Tangenten-Morphs, 16 mit UV je Materialkarte,
    //    32 mit Eingaben der UV-Programme, 64 mit rohen Attributen der Materialprogramme,
    //    128 mit deren Weltmatrixträger für Hautrichtungen;
    // y: Zahl der Verformungen,
    // z: Zahl der Eckpunkte des Modells,
    // w: wie viele Matrizen hinter der des Exemplars die Gewichte stehen (eine Matrix, sechzehn Gewichte)
    vec4 morph;
#if defined(SKIN_NORMALS_WEIGHTED) || (defined(SKINNED) && (defined(UV_PROGRAMS) || defined(SHADOW_PROGRAM)))
    // x: vorzeichenbehafteter Abstand vom Hautanfang zum Weltmatrixträger; y (nur Schatten mit Maske): 1 mit
    // gewichteten Hautnormalen
    vec4 skin_world;
#endif
} shape;

// Farbe des Eckpunkts; weiß und deckend, wenn das Modell keine hat.
vec4 vertex_color() {
    return (int(shape.morph.x) & 1) != 0 ? extras.value[gl_VertexIndex] : vec4(1.0);
}

// Zweite Texturkoordinate des Eckpunkts (sie zeigt in die Lichtkarte); null, wenn das Modell keine hat.
vec2 second_uv() {
    int flags = int(shape.morph.x);
    if ((flags & 2) == 0) return vec2(0.0);
    return extras.value[((flags & 1) != 0 ? int(shape.morph.z) : 0) + gl_VertexIndex].xy;
}

// Verschiebt Ort und Normale des Eckpunkts um die Verformungen mit ihren Gewichten für das Exemplar, dessen Matrix
// die Nummer instance hat.
void apply_morphs(uint instance, inout vec3 position, inout vec3 normal) {
    int targets = int(shape.morph.y);
    if (targets == 0) return;
    int count = int(shape.morph.z);
    int flags = int(shape.morph.x);
    int first = ((flags & 1) != 0 ? count : 0) + ((flags & 2) != 0 ? count : 0);
    mat4 weights = transforms.model[instance + uint(shape.morph.w)];
    for (int target = 0; target < targets; target++) {
        float weight = weights[target / 4][target % 4];
        if (weight == 0.0) continue;
        int at = first + 2 * (target * count + gl_VertexIndex);
        position += weight * extras.value[at].xyz;
        normal += weight * extras.value[at + 1].xyz;
    }
}

#ifdef TANGENTS
vec4 vertex_tangent(uint instance) {
    int flags = int(shape.morph.x);
    if ((flags & 4) == 0) return vec4(0.0);
    int count = int(shape.morph.z);
    int targets = int(shape.morph.y);
    int first = ((flags & 1) != 0 ? count : 0) + ((flags & 2) != 0 ? count : 0) + 2 * count * targets;
    vec4 tangent = extras.value[first + gl_VertexIndex];
    if ((flags & 8) != 0 && targets > 0 && tangent.w != 0.0) {
        mat4 weights = transforms.model[instance + uint(shape.morph.w)];
        for (int target = 0; target < targets; target++) {
            float weight = weights[target / 4][target % 4];
            tangent.xyz += weight * extras.value[first + (target + 1) * count + gl_VertexIndex].xyz;
        }
    }
    return tangent;
}
#endif

#ifdef MATERIAL_UVS
// Texturkoordinaten der Materialkarten (set-model-material-uvs), schon transformiert: paarweise Farbe/Normale,
// Oberfläche/Glanzstärke, Glanzfarbe/Emission. Ohne sie (Bit 16 fehlt) nimmt jede Karte uv.
void map_uvs(vec2 uv, out vec4 first_pair, out vec4 second_pair, out vec4 third_pair) {
    int flags = int(shape.morph.x);
    if ((flags & 16) == 0) {
        first_pair = vec4(uv, uv);
        second_pair = vec4(uv, uv);
        third_pair = vec4(uv, uv);
        return;
    }
    int count = int(shape.morph.z);
    int targets = int(shape.morph.y);
    int at = ((flags & 1) != 0 ? count : 0) + ((flags & 2) != 0 ? count : 0) + 2 * count * targets
           + ((flags & 4) != 0 ? count : 0) + ((flags & 8) != 0 ? count * targets : 0) + 3 * gl_VertexIndex;
    first_pair = extras.value[at];
    second_pair = extras.value[at + 1];
    third_pair = extras.value[at + 2];
}
#endif

#if defined(UV_PROGRAMS) || defined(SHADOW_PROGRAM)
// Eingaben der UV-Programme (set-model-uv-program): TEXCOORD_1 und TEXCOORD_2 roh, die wirksame Farbe
// (_UV_COLOR) und Normale (_UV_NORMAL), unverändert. Ohne sie (Bit 32 fehlt) null.
void program_inputs(out vec4 layers, out vec4 color, out vec3 normal) {
    int flags = int(shape.morph.x);
    if ((flags & 32) == 0) {
        layers = vec4(0.0);
        color = vec4(0.0);
        normal = vec3(0.0);
        return;
    }
    int count = int(shape.morph.z);
    int targets = int(shape.morph.y);
    int at = ((flags & 1) != 0 ? count : 0) + ((flags & 2) != 0 ? count : 0) + 2 * count * targets
           + ((flags & 4) != 0 ? count : 0) + ((flags & 8) != 0 ? count * targets : 0)
           + ((flags & 16) != 0 ? 3 * count : 0) + 3 * gl_VertexIndex;
    layers = extras.value[at];
    color = extras.value[at + 1];
    normal = extras.value[at + 2].xyz;
}

// Rohes Attribut _MP_k (k = 0..3) des Eckpunkts, Bit für Bit wie in der Datei; ohne sie (Bit 64 fehlt) null.
vec4 program_attribute(uint k) {
    int flags = int(shape.morph.x);
    if ((flags & 64) == 0) return vec4(0.0);
    int count = int(shape.morph.z);
    int targets = int(shape.morph.y);
    int at = ((flags & 1) != 0 ? count : 0) + ((flags & 2) != 0 ? count : 0) + 2 * count * targets
           + ((flags & 4) != 0 ? count : 0) + ((flags & 8) != 0 ? count * targets : 0)
           + ((flags & 16) != 0 ? 3 * count : 0) + ((flags & 32) != 0 ? 3 * count : 0) + 4 * gl_VertexIndex;
    return extras.value[at + int(k & 3u)];
}
#endif
