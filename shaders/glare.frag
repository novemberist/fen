#version 450

// Dauerblendung: ein breiter Schleier um jede sichtbare gezielte Quelle, in ein eigenes Ziel (Viertel der Szene;
// glare_add.frag legt es weich vergrößert ins Optikziel der Flares, vor der Tonwertkurve). Er hängt nur am Winkel
// zwischen dem Blickstrahl des Bildpunkts und der Richtung zur Quelle, nicht an der Öffnung der Kamera: Ein Zoom
// verteilt ihn auf mehr Bildpunkte, gleich hell bei gleichem Winkel. Die Sichtbarkeit jeder Quelle kommt aus demselben
// Bild wie bei den Flares (flare_visibility.frag), ohne Verlauf. Rechnung und Grenzen auf der CPU: glare_spread in
// src/render/flares.f90.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D visibility;

const int GLARE_SOURCES = 32;
// Sehnen von 1, 30 und 45 Grad (GLARE_CORE, GLARE_FADE, GLARE_END) und größter Beitrag einer Quelle (GLARE_CAP).
const float CORE = 0.017453071;
const float FADE = 0.51763809;
const float END = 0.76536686;
const float CAP = 200.0;

layout(set = 3, binding = 0) uniform Glare {
    // x Zahl der Quellen, y und z tan der halben Öffnung waagrecht und senkrecht
    vec4 settings;
    // je Quelle zwei Vierer: xyz Richtung im Raum der Kamera (Länge 1), w Nummer im Bild der Sichtbarkeit;
    // rgb Energie (Farbe mal Stärken, Abnahme mit dem Abstand, manuelle Belichtung)
    vec4 source[2 * GLARE_SOURCES];
} glare;

void main() {
    vec3 ray = normalize(vec3(in_screen * glare.settings.yz, -1.0));
    vec3 sum = vec3(0.0);
    int count = int(glare.settings.x + 0.5);
    for (int i = 0; i < count; i++) {
        vec4 aim = glare.source[2 * i];
        float seen = texelFetch(visibility, ivec2(int(aim.w + 0.5), 0), 0).r;
        if (seen <= 0.0) continue;
        float chord = length(ray - aim.xyz);
        float spread = CORE * CORE / (chord * chord + CORE * CORE) * (1.0 - smoothstep(FADE, END, chord));
        sum += min(glare.source[2 * i + 1].rgb * (seen * spread), vec3(CAP));
    }
    out_color = vec4(sum, 1.0);
}
