// Erdmodell. Längen in km für stabile Kugelschnitte, Koeffizienten je km. Eigene Quadratur.
const float ATM_PI = 3.141592653589793;
const float ATM_RADIUS = 6371.0;
const float ATM_TOP = 6471.0;
const vec3 ATM_RAYLEIGH = vec3(0.005802, 0.013558, 0.033100);
const vec3 ATM_OZONE = vec3(0.000650, 0.001881, 0.000085);

// Alle Compute-Kerne benutzen denselben std140-Block, nur Vierer.
#ifndef ATM_FRAGMENT
layout(std140, set=2, binding=0) uniform Atmosphere {
#else
layout(std140, set=3, binding=AIR_UNIFORM) uniform Atmosphere {
#endif
    vec4 sun;                    // Richtung zur Sonne, w: Aerosolfaktor
    vec4 source;                 // extraterrestrische Bestrahlung in Engineeinheiten
    vec4 eye;                    // x: Höhe in km, y: Luftreichweite km, z: Bodenalbedo
    vec4 forward;
    vec4 right;
    vec4 up;
    vec4 sky_diffuse[6];
    vec4 cloud_base;             // x: Höhe der Wolkenschicht über dem Meer in m
} atmosphere;

float atm_exit(vec3 p, vec3 d, float radius) {
    float r = length(p);
    float b = dot(p,d);
    float delta = b*b + (radius-r)*(radius+r);
    if (delta < 0.0) return -1.0;
    float root = sqrt(delta);
    float near_hit = -b-root;
    return near_hit > 0.00001 ? near_hit : max(-b+root,0.0);
}
bool atm_ground(vec3 p, vec3 d) {
    float r = length(p);
    float b = dot(p,d);
    return b < 0.0 && b*b > (r-ATM_RADIUS)*(r+ATM_RADIUS);
}
float atm_length(vec3 p, vec3 d) {
    float top = atm_exit(p,d,ATM_TOP);
    return atm_ground(p,d) ? min(top,atm_exit(p,d,ATM_RADIUS)) : top;
}
void atm_medium(vec3 p, out vec3 extinction, out vec3 rayleigh, out vec3 mie) {
    float h = max(length(p)-ATM_RADIUS,0.0);
    rayleigh = ATM_RAYLEIGH * exp(-h/8.0);
    mie = vec3(0.003996 * atmosphere.sun.w * exp(-h/1.2));
    float ozone = max(0.0,1.0-abs(h-25.0)/15.0);
    extinction = rayleigh + mie/0.9 + ATM_OZONE*ozone;
}
// Dichte nahe Boden und Horizont konzentriert, Texelzentren einschließlich Randwerten.
vec2 atm_trans_uv(vec3 p, vec3 d) {
    float h = clamp((length(p)-ATM_RADIUS)/100.0,0.0,1.0);
    float mu = clamp(dot(normalize(p),d),-1.0,1.0);
    return vec2(0.5+0.5*sign(mu)*sqrt(abs(mu)),sqrt(h));
}
vec2 atm_texel(vec2 uv, ivec2 extent) {
    return (vec2(0.5)+uv*vec2(extent-1))/vec2(extent);
}
vec3 atm_trans(sampler3D table, vec3 p, vec3 d) {
    if (atm_ground(p,d)) return vec3(0.0);
    return texture(table,vec3(atm_texel(atm_trans_uv(p,d),textureSize(table,0).xy),0.5)).rgb;
}
float atm_ray_phase(float cosine) { return 3.0*(1.0+cosine*cosine)/(16.0*ATM_PI); }
float atm_mie_phase(float cosine) {
    const float g = 0.8;
    return (1.0-g*g)/(4.0*ATM_PI*pow(max(1.0+g*g-2.0*g*cosine,0.001),1.5));
}
vec3 atm_weight(vec3 extinction, float ds) {
    return (vec3(1.0)-exp(-extinction*ds))/max(extinction,vec3(1e-9));
}
// Höhenwinkel mit quadratischer Verdichtung am geometrischen Horizont.
vec3 atm_view_direction(vec2 uv) {
    float a = (uv.x*2.0-1.0)*ATM_PI;
    float v = uv.y*2.0-1.0;
    float e = sign(v)*v*v*ATM_PI*0.5;
    vec3 horizontal = normalize(vec3(atmosphere.sun.x,0.0,atmosphere.sun.z)+vec3(1e-8,0.0,0.0));
    vec3 side = vec3(-horizontal.z,0.0,horizontal.x);
    return cos(e)*(cos(a)*horizontal+sin(a)*side)+vec3(0.0,sin(e),0.0);
}
vec2 atm_view_uv(vec3 d) {
    vec3 horizontal = normalize(vec3(atmosphere.sun.x,0.0,atmosphere.sun.z)+vec3(1e-8,0.0,0.0));
    vec3 side = vec3(-horizontal.z,0.0,horizontal.x);
    float e = asin(clamp(d.y,-1.0,1.0))/(ATM_PI*0.5);
    return vec2(atan(dot(d,side),dot(d,horizontal))/(2.0*ATM_PI)+0.5,0.5+0.5*sign(e)*sqrt(abs(e)));
}
