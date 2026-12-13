#version 450
#extension GL_EXT_samplerless_texture_functions : require

// Abschluss der Abtastungen (Mehrfachabtastung): Der Durchgang mit mehreren Abtastungen hat Oberfläche und Tiefe als
// Bits in Ganzzahlzielen geschrieben, und das Auflösen hat je Bildpunkt genau eine Abtastung behalten. Hier kommen
// beide in die gewöhnlichen Ziele mit einer Abtastung: die vier Halbzahlen unverändert in die Oberfläche
// (surface_texture), die Tiefe über gl_FragDepth in die Tiefe der Szene. Alle Leser danach (Decals, Spiegelungen,
// Nebel, Umgebungsverdeckung, Orakel, Linien) bleiben, wie sie sind. SDL3 GPU erlaubt auf Ganzzahlformaten keinen
// Sampler; gelesen wird deshalb als Speicherbild (GRAPHICS_STORAGE_READ), Bildpunkt für Bildpunkt. Das Vulkan-Backend
// von SDL legt lesbare Speicherbilder der Grafikstufen als Bild ohne Sampler an (VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE),
// nicht als Speicherbild: deshalb utexture2D mit texelFetch, nicht uimage2D (mit uimage2D meldet die Prüfschicht
// VUID-VkGraphicsPipelineCreateInfo-layout-07990).
//
// Mit -DMSAA_COMPRESSED (msaa_unpack.frag.spv): Die Farbe hat das Auflösen gestaucht gemittelt (msaa_compress.glsl) in
// ein eigenes Bild gelegt; hier wird sie entpackt und kommt als erstes Ziel in scene_texture, die Oberfläche als
// zweites. Ohne die Angabe löst SDL die Farbe direkt nach scene_texture auf.
#ifdef MSAA_COMPRESSED
#extension GL_GOOGLE_include_directive : require
#include "lighting.glsl"
#include "msaa_compress.glsl"
layout(set = 2, binding = 0) uniform sampler2D packed_color;
layout(set = 2, binding = 1) uniform utexture2D surface_bits;
layout(set = 2, binding = 2) uniform utexture2D depth_bits;

layout(location = 0) out vec4 out_color;
layout(location = 1) out vec4 out_surface;
#else
layout(set = 2, binding = 0) uniform utexture2D surface_bits;
layout(set = 2, binding = 1) uniform utexture2D depth_bits;

layout(location = 0) out vec4 out_surface;
#endif

void main() {
    ivec2 pixel = ivec2(gl_FragCoord.xy);
#ifdef MSAA_COMPRESSED
    vec4 packed = texelFetch(packed_color, pixel, 0);
    out_color = vec4(msaa_expand(packed.rgb), packed.a);
#endif
    uvec4 surface = texelFetch(surface_bits, pixel, 0);
    out_surface = vec4(unpackHalf2x16(surface.x).x, unpackHalf2x16(surface.y).x, unpackHalf2x16(surface.z).x,
                       unpackHalf2x16(surface.w).x);
    gl_FragDepth = uintBitsToFloat(texelFetch(depth_bits, pixel, 0).x);
}
