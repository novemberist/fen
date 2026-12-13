#version 450

// Kantenglättung im fertigen Bild (FXAA, die schlanke Fassung nach Timothy Lottes): Wo die Helligkeit zwischen
// Nachbarn springt, wird entlang der Kante gemittelt. Flächen ohne Kante bleiben unverändert.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D image;

layout(set = 3, binding = 0) uniform Smooth {
    vec4 settings;      // x, y: Größe eines Bildpunkts in Texturkoordinaten
} smoothing;

const float SPAN = 8.0;
const float REDUCE_SHARE = 1.0 / 8.0;
const float REDUCE_LEAST = 1.0 / 128.0;

// Helligkeit, wie das Auge sie wahrnimmt (die Textur liefert lineare Werte).
float luma(vec3 color) {
    return dot(sqrt(max(color, vec3(0.0))), vec3(0.299, 0.587, 0.114));
}

void main() {
    vec2 uv = vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5);
    vec2 t = smoothing.settings.xy;
    vec3 center = texture(image, uv).rgb;
    float north_west = luma(texture(image, uv + vec2(-t.x, -t.y)).rgb);
    float north_east = luma(texture(image, uv + vec2(t.x, -t.y)).rgb);
    float south_west = luma(texture(image, uv + vec2(-t.x, t.y)).rgb);
    float south_east = luma(texture(image, uv + vec2(t.x, t.y)).rgb);
    float middle = luma(center);
    float darkest = min(middle, min(min(north_west, north_east), min(south_west, south_east)));
    float brightest = max(middle, max(max(north_west, north_east), max(south_west, south_east)));

    // Richtung entlang der Kante: quer zum Helligkeitsgefälle.
    vec2 direction = vec2(-((north_west + north_east) - (south_west + south_east)),
                          (north_west + south_west) - (north_east + south_east));
    float reduce = max((north_west + north_east + south_west + south_east) * 0.25 * REDUCE_SHARE, REDUCE_LEAST);
    float shortest = 1.0 / (min(abs(direction.x), abs(direction.y)) + reduce);
    direction = clamp(direction * shortest, vec2(-SPAN), vec2(SPAN)) * t;

    vec3 narrow = 0.5 * (texture(image, uv + direction * (1.0 / 3.0 - 0.5)).rgb
                         + texture(image, uv + direction * (2.0 / 3.0 - 0.5)).rgb);
    vec3 wide = 0.5 * narrow + 0.25 * (texture(image, uv - 0.5 * direction).rgb + texture(image, uv + 0.5 * direction).rgb);
    float wide_luma = luma(wide);
    // Greift die weite Mittelung über die Kante hinaus, gilt die enge.
#ifdef STAGE_ALPHA
    // Bühnenansicht: Das Bild ist vormultipliziert; Deckung und Farbe werden mit denselben Gewichten gemittelt,
    // sonst trüge ein durchsichtiger Bildpunkt neben der Kante Farbe (ein heller Saum über dem Spielbild).
    vec4 narrow4 = 0.5 * (texture(image, uv + direction * (1.0 / 3.0 - 0.5))
                          + texture(image, uv + direction * (2.0 / 3.0 - 0.5)));
    vec4 wide4 = 0.5 * narrow4 + 0.25 * (texture(image, uv - 0.5 * direction) + texture(image, uv + 0.5 * direction));
    out_color = wide_luma < darkest || wide_luma > brightest ? narrow4 : wide4;
#else
    out_color = vec4(wide_luma < darkest || wide_luma > brightest ? narrow : wide, 1.0);
#endif
}
