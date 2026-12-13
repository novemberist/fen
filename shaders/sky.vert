#version 450

// Ein Dreieck, das das ganze Bild bedeckt; die Eckpunkte entstehen aus ihrer Nummer, ohne Vertex-Buffer.
layout(location = 0) out vec2 out_screen;

void main() {
    vec2 corner = vec2((gl_VertexIndex << 1) & 2, gl_VertexIndex & 2);
    out_screen = corner * 2.0 - 1.0;
    gl_Position = vec4(out_screen, 1.0, 1.0);
}
