#version 450

// Bänder: unbeleuchtet, ohne Nebel. Die Farbe ist schon mit der Deckkraft malgenommen; die Pipeline legt sie über das
// Bild und lässt davon stehen, was die Deckkraft nicht verdeckt.
layout(location = 0) flat in vec4 in_color;

layout(location = 0) out vec4 out_color;

void main() {
    out_color = in_color;
}
