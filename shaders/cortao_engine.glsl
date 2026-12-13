// Gemeinsame Hülle der CORTAO-Durchgänge (cortao_prepass.comp, cortao_main.comp) und des Weichzeichners
// (cortao_tiled_blur_h.comp, cortao_tiled_blur_v.comp): was die Engine liefert und CORTAO erwartet. Die Kerne unter
// third_party/cortao/ bleiben unverändert (MIT, Lizenz dort; einzige Weiche CORTAO_TILED_RANDOM in
// CORTAOMainPass.h).

// Blick der Kamera, wie ihn alle Uniform-Blöcke hinter den Parametern von CORTAO tragen.
struct EngineView {
    vec4 right;     // xyz: Rechts der Kamera in der Welt (Länge 1)
    vec4 up;        // xyz: Oben der Kamera in der Welt (Länge 1)
    vec4 forward;   // xyz: Blickrichtung in der Welt (Länge 1); der Raum der Kamera blickt entlang -z
    vec4 lens;      // x, y: Tangens des halben Öffnungswinkels waagerecht und senkrecht; z nah, w fern
};

// Abstand von der Kamera entlang der Blickachse zu einer Tiefe 0..1 (nah 0, fern 1).
float engine_linear_depth(EngineView view, float d) {
    return view.lens.z * view.lens.w / (view.lens.w - d * (view.lens.w - view.lens.z));
}

// Tiefe 1 (Himmel) für alles, was am fernen Rand liegt; sonst die Tiefe selbst.
// CORTAO erkennt den Himmel am genauen Wert 1.
float engine_sky_depth(EngineView view, float d) {
    return engine_linear_depth(view, d) > 0.999 * view.lens.w ? 1.0 : d;
}

// Normale aus der Oberfläche (surface_texture.rg, gestaucht wie in mesh.frag; Umkehrung wie unpack_normal in
// reflect.frag), in der Welt.
vec3 engine_unpack_normal(vec2 packed) {
    vec2 f = packed * 2.0 - 1.0;
    vec3 n = vec3(f.x, 1.0 - abs(f.x) - abs(f.y), f.y);
    float t = clamp(-n.y, 0.0, 1.0);
    n.x += n.x >= 0.0 ? -t : t;
    n.z += n.z >= 0.0 ? -t : t;
    return normalize(n);
}

// Von der Welt in den Raum der Kamera gedreht (x rechts, y oben, z zur Kamera hin).
vec3 engine_view_normal(EngineView view, vec3 n) {
    return vec3(dot(n, view.right.xyz), dot(n, view.up.xyz), -dot(n, view.forward.xyz));
}

// Ort im Raum der Kamera zu Texturkoordinate (links oben 0) und Abstand.
vec3 engine_view_position(EngineView view, vec2 uv, float z) {
    return vec3(vec2(uv.x * 2.0 - 1.0, 1.0 - uv.y * 2.0) * view.lens.xy * z, -z);
}

// Eine Normale im Raum der Kamera für die Rechnung von CORTAO tauglich machen. Frisvads Basen (im Kern) teilen durch
// 1 + n.z: Bei n.z = -1 (Fläche genau von der Kamera weg) wäre das eine Division durch 0, und die Basis würde NaN.
// Solche Flächen sind ohnehin abgewandt; ihre Normale wird auf 0,999 der Länge 1 zurückgenommen (n.z höchstens
// -0,999), ohne die Richtung sonst zu ändern.
vec3 engine_safe_normal(vec3 n) {
    const float LIMIT = -0.999;
    if (n.z > LIMIT) return n;
    vec2 sideways = n.xy;
    float length_xy = length(sideways);
    // Genau nach hinten (0, 0, -1): kein Vorzeichen für x/y; irgendeine feste Richtung quer genügt.
    if (length_xy < 1e-6) return vec3(sqrt(1.0 - LIMIT * LIMIT), 0.0, LIMIT);
    return vec3(sideways / length_xy * sqrt(1.0 - LIMIT * LIMIT), LIMIT);
}
