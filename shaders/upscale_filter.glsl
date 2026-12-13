// Filter für Szene und Pixelebenen. Der Aufrufer gibt den Ursprung jedes Bildes getrennt an.
vec4 sample_canvas(sampler2D image, ivec2 p, vec2 step_size, vec2 offset, int mode) {
    ivec2 source = textureSize(image, 0);
    vec2 center = (vec2(p) + 0.5) * step_size + offset;
    if (mode == 3 || any(greaterThan(step_size, vec2(1.0)))) {
        // Flächenanteil jedes angeschnittenen Quelltexels am Zielpixel.
        vec2 a = vec2(p) * step_size + offset;
        vec2 b = min(vec2(source), vec2(p + 1) * step_size + offset);
        vec4 sum = vec4(0);
        for (int y = int(a.y); y < int(ceil(b.y)); ++y) {
            float h = min(b.y, y+1.0) - max(a.y, float(y));
            for (int x = int(a.x); x < int(ceil(b.x)); ++x) {
                float w = min(b.x, x+1.0) - max(a.x, float(x));
                sum += (w*h) * texelFetch(image, ivec2(x,y), 0);
            }
        }
        return sum / ((b.x-a.x)*(b.y-a.y));
    } else if (mode == 2) {
        vec2 uv = (floor(center) + 0.5 + max((fract(center)-1.0)/step_size + 0.5, 0.0)
                   - max(0.5-fract(center)/step_size, 0.0)) / source;
        return texture(image, uv);
    } else {
        return texelFetch(image, ivec2(center), 0);
    }
}
