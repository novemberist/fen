// Anschluss der SMAA-Referenz (smaa.glsl) an die Engine; eigener Teil, Lizenz der Engine. Wird von smaa_edges.frag,
// smaa_weights.frag und smaa_blend.frag eingebunden, nach deren Samplern.
//
// - Sprachschicht SMAA_CUSTOM_SL: dieselben Abbildungen wie der GLSL-4-Weg der Referenz, damit die Kantenerkennung
//   ihr Lesen selbst bestimmen kann. Mit SMAA_GAMMA_INPUT liefert SMAASamplePoint sRGB-kodierte Werte: Die
//   Kantenerkennung erwartet Gammawerte, finished ist aber eine sRGB-Textur, deren Sampler linear liefert, und SDL3
//   GPU kennt keine zweite Sicht ohne sRGB. Das Mischen liest dagegen linear und schreibt in ein sRGB-Ziel, wie die
//   Referenz es verlangt.
// - Stufe HIGH (Schwelle 0,1, 16 Suchschritte, 8 diagonal, Eckenrundung 25), keine Prädikation, keine Reprojektion.
// - SMAA_RT_METRICS kommt aus dem Uniform-Block: 1/Breite, 1/Höhe, Breite, Höhe der Szene.
// - Die Teile für den Eckpunkt-Shader (Versätze) laufen im Fragment-Shader; der Abschluss zeichnet alle Durchgänge mit
//   sky.vert. Texturkoordinaten kommen aus gl_FragCoord, also genau aus den Mitten der Bildpunkte.

layout(set = 3, binding = 0) uniform Smaa {
    vec4 metrics;
    vec4 unused;
} smaa;

#define SMAA_RT_METRICS smaa.metrics
#define SMAA_PRESET_HIGH
#define SMAA_CUSTOM_SL
#define SMAATexture2D(tex) sampler2D tex
#define SMAATexturePass2D(tex) tex
#define SMAASampleLevelZero(tex, coord) textureLod(tex, coord, 0.0)
#define SMAASampleLevelZeroPoint(tex, coord) textureLod(tex, coord, 0.0)
#define SMAASampleLevelZeroOffset(tex, coord, offset) textureLodOffset(tex, coord, 0.0, offset)
#define SMAASample(tex, coord) texture(tex, coord)
#ifdef SMAA_GAMMA_INPUT
// Genaue sRGB-Kurve, wie sie das Ziel beim Schreiben anwendet.
vec4 smaa_gamma(vec4 linear) {
    vec3 c = clamp(linear.rgb, 0.0, 1.0);
    return vec4(mix(c * 12.92, 1.055 * pow(c, vec3(1.0 / 2.4)) - 0.055, step(0.0031308, c)), linear.a);
}
#define SMAASamplePoint(tex, coord) smaa_gamma(texture(tex, coord))
#else
#define SMAASamplePoint(tex, coord) texture(tex, coord)
#endif
#define SMAASampleOffset(tex, coord, offset) texture(tex, coord, offset)
#define SMAA_FLATTEN
#define SMAA_BRANCH
#define lerp(a, b, t) mix(a, b, t)
#define saturate(a) clamp(a, 0.0, 1.0)
#define mad(a, b, c) fma(a, b, c)
#define SMAAGather(tex, coord) textureGather(tex, coord)
#define float2 vec2
#define float3 vec3
#define float4 vec4
#define int2 ivec2
#define int3 ivec3
#define int4 ivec4
#define bool2 bvec2
#define bool3 bvec3
#define bool4 bvec4

#include "smaa.glsl"

// Texturkoordinate der Mitte dieses Bildpunkts (Ursprung links oben, wie bei SDL3 GPU).
vec2 smaa_texcoord() {
    return gl_FragCoord.xy * SMAA_RT_METRICS.xy;
}
