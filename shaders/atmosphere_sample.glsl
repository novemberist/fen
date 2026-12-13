// Nur in den Fragmentvarianten mit Atmosphäre; der Lighting-Block bleibt unverändert.
#define ATM_FRAGMENT
#include "atmosphere_model.glsl"
#include "atmosphere_world.glsl"
layout(set=2,binding=AIR_BINDING) uniform sampler3D atmosphere_light;
layout(set=2,binding=AIR_BINDING+1) uniform sampler3D atmosphere_transmission;
vec3 air_coordinate(vec3 delta) {
    float distance=length(delta);
    vec3 d=delta/max(distance,1e-8);
    float front=max(dot(d,atmosphere.forward.xyz),1e-6);
    vec2 xy=vec2(dot(d,atmosphere.right.xyz)/dot(atmosphere.right.xyz,atmosphere.right.xyz),
                 dot(d,atmosphere.up.xyz)/dot(atmosphere.up.xyz,atmosphere.up.xyz))/front;
    vec3 uv=vec3(xy*0.5+0.5,sqrt(clamp(distance/(1000.0*atmosphere.eye.y),0.0,1.0)));
    vec3 extent=vec3(textureSize(atmosphere_light,0));
    return (vec3(0.5)+clamp(uv,vec3(0.0),vec3(1.0))*(extent-1.0))/extent;
}
vec3 air_tail(float distance_to_point) {
    float remaining=max(distance_to_point*0.001-atmosphere.eye.y,0.0);
    if (remaining<=0.0) return vec3(1.0);
    vec3 ext,r,m;
    atm_medium(vec3(0.0,ATM_RADIUS+atmosphere.eye.x,0.0),ext,r,m);
    return exp(-ext*remaining);
}
vec3 air_transmission(vec3 delta) {
    return texture(atmosphere_transmission,air_coordinate(delta)).rgb*air_tail(length(delta));
}
vec3 with_fog(vec3 color, vec3 to_point, float distance_to_point) {
    vec3 uv=air_coordinate(to_point*distance_to_point);
    vec3 l=texture(atmosphere_light,uv).rgb;
    vec3 t=texture(atmosphere_transmission,uv).rgb;
    // Außerhalb des lokalen 32-km-Bereichs stetiger Übergang zur asymptotischen Quelle.
    // L/T ist dort eine Näherung, kein zusätzlicher Dunst.
    if (distance_to_point>1000.0*atmosphere.eye.y) {
        vec3 tail=air_tail(distance_to_point);
        l += t*(l/max(vec3(1e-4),vec3(1.0)-t))*(vec3(1.0)-tail);
        t *= tail;
    }
    return l+t*color;
}
