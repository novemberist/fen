#version 450

// Legt die Bildraumverdeckung in die Szene (src/render/renderer.f90, bake_occlusion): am Ende der Welt, nach den
// übermalenden Decals, vor POV-Modellen, Partikeln, Welttext, Spiegelungen im Bildraum und Volumennebel. So bleiben
// POV-Modelle frei von ihr (deckend wie durchsichtig: ein halb durchsichtiger Teil zeigt die verdeckte Welt dahinter
// zu seinem Anteil), und Bilder mit und ohne POV-Modell rechnen die Welt gleich. Die Pipeline mischt mit der
// Deckkraft als Faktor für das Vorhandene: Ergebnis = Szene · mix(1, Verdeckung, Stärke).
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D occlusion_map;

layout(set = 3, binding = 0) uniform Apply {
    vec4 settings;      // x: Stärke
} apply;

void main() {
    float occlusion = texelFetch(occlusion_map, ivec2(gl_FragCoord.xy), 0).r;
    out_color = vec4(0.0, 0.0, 0.0, mix(1.0, occlusion, apply.settings.x));
}
