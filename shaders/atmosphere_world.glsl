// Gemeinsames Weltlicht ohne Sonnenscheibe. Direkter Sonnenglanz bleibt eine einzige eigene Quelle.
layout(std430,set=2,binding=WORLD_BINDING) readonly buffer WorldSky {
    vec4 radiance[512];
} world_sky;
#define WORLD_TABLE world_sky.radiance
#include "sky_supply.glsl"
#undef WORLD_TABLE
vec3 sky_irradiance(vec3 n) {
    vec3 color=vec3(0.0);
    for(int axis=0;axis<3;axis++) {
        int face=2*axis+(n[axis]>=0.0?0:1);
        color+=n[axis]*n[axis]*atmosphere.sky_diffuse[face].rgb;
    }
    return color;
}
vec3 sky_gradient(vec3 d) {
    vec3 sky=world_radiance(d);
    return sky;
}

