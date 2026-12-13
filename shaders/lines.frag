#version 450

// Eine Strecke der Debug-Ansichten in ihrer Farbe; gezeichnet nach der Nachbearbeitung, also ohne Licht, Dunst und
// Tonwertkurve.
layout(location = 0) in vec4 in_color;

layout(location = 0) out vec4 out_color;

void main() {
    out_color = in_color;
}
