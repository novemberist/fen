#version 450

// Legt den Reflexionsweg mit Proben zum Bild dazu (reflect.frag mit PROBES). Wie volume_apply.frag neun Proben im
// Quadrat, aber nur von derselben Fläche: Die Probe verändert ganze Flächen kräftig, und bei halber Auflösung färbte
// das sonst den Boden einen Streifen weit auf die Wand. Ohne Proben bleibt es bei volume_apply.frag.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D volume_map;
layout(set = 2, binding = 1) uniform sampler2D depth_map;
layout(set = 2, binding = 2) uniform sampler2D surface_map;

layout(set = 3, binding = 0) uniform Lens {
    vec4 lens; // x nah, y fern
} view;

// So nah beieinander gelten neun Proben als gleich (linear); gemittelt irrt das um weniger, höchstens ein paar Stufen von
// 255 im Dunkeln, sonst unter einer.
const float EVEN_LEAST = 0.001;
const float EVEN_SHARE = 0.02;

ivec2 half_size, whole_size, half_here;
vec4 here;
float depth, apart;

float linear_depth(float d) {
    return view.lens.x * view.lens.y / (view.lens.y - d * (view.lens.y - view.lens.x));
}

ivec2 half_at(int x, int y) {
    return clamp(half_here + ivec2(x, y), ivec2(0), half_size - 1);
}

// Ob der Bildpunkt halber Auflösung dieselbe Fläche gelesen hat: mit genau dem vollen Bildpunkt, den reflect.frag nahm.
bool same_surface(ivec2 at) {
    ivec2 own = min(at * 2 + 1, whole_size - 1);
    vec2 turned = texelFetch(surface_map, own, 0).rg - here.rg;
    return dot(turned, turned) <= 0.01 && abs(linear_depth(texelFetch(depth_map, own, 0).r) - depth) <= apart;
}

void main() {
    out_color = vec4(0.0);
    ivec2 pixel = ivec2(gl_FragCoord.xy);
    here = texelFetch(surface_map, pixel, 0);
    if (here.a <= 0.0) return;
    half_size = textureSize(volume_map, 0);
    half_here = pixel / 2;
    // Fast überall sind die neun Proben (fast) gleich, und dann ist es einerlei, von welcher Fläche sie stammen: Das spart
    // 20 Abtastungen von Tiefe und Oberfläche je Bildpunkt. Nur an Kanten wird nach Flächen gewählt.
    vec3 values[9];
    vec3 total = vec3(0.0), lowest = vec3(1.0e9), highest = vec3(-1.0e9);
    for (int k = 0; k < 9; k++) {
        values[k] = texelFetch(volume_map, half_at(k % 3 - 1, k / 3 - 1), 0).rgb;
        total += values[k];
        lowest = min(lowest, values[k]);
        highest = max(highest, values[k]);
    }
    if (all(lessThanEqual(highest - lowest, EVEN_LEAST + EVEN_SHARE * max(abs(lowest), abs(highest))))) {
        out_color = vec4(total / 9.0, 0.0);
        return;
    }
    whole_size = textureSize(surface_map, 0);
    depth = linear_depth(texelFetch(depth_map, pixel, 0).r);
    apart = 0.05 + 0.02 * depth;
    vec3 sum = vec3(0.0);
    float weight = 0.0;
    // Rauschen des Bildraums (oder ein Verlauf): Liegen die vier Ecken auf dieser Fläche, gilt das für das ganze Quadrat.
    bool whole = same_surface(half_at(-1, -1)) && same_surface(half_at(1, -1))
              && same_surface(half_at(-1, 1)) && same_surface(half_at(1, 1));
    for (int k = 0; k < 9; k++) {
        if (!whole && !same_surface(half_at(k % 3 - 1, k / 3 - 1))) continue;
        sum += values[k];
        weight += 1.0;
    }
    if (weight > 0.0) out_color = vec4(sum / weight, 0.0);
}
