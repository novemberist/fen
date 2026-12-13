#version 450
#extension GL_GOOGLE_include_directive : require
layout(location=0) in vec2 in_screen;
layout(location=0) out vec4 out_color;
#define ATMOSPHERE
#define AIR_UNIFORM 1
#define AIR_BINDING 2
#define WORLD_BINDING 4
#include "lighting.glsl"
#ifdef MSAA_COMPRESS
// Fassung für den Durchgang mit mehreren Abtastungen: helle Werte gestaucht, msaa_compress.glsl; main heißt dafür
// sky_shade.
#include "msaa_compress.glsl"
#define main sky_shade
#endif
layout(set=2,binding=0) uniform sampler3D sky_view;
layout(set=2,binding=1) uniform sampler3D transmittance;

vec4 layer_cloud(vec3 d) {
    if(lighting.clouds.x<=0.0 || lighting.camera_position.y>=lighting.clouds.y) return vec4(0,0,0,1);
    // Schnitt mit der Erdschale in Höhe der Wolkenschicht, keine künstliche 60-km-Kuppel.
    vec3 p=vec3(0,ATM_RADIUS+atmosphere.eye.x,0);
    float radius=ATM_RADIUS+max(atmosphere.cloud_base.x*0.001,0.001);
    float reach=atm_exit(p,d,radius)*1000.0;
    if(reach<=0.0 || reach>30000.0) return vec4(0,0,0,1);
    vec2 place=lighting.camera_position.xz+d.xz*reach;
    float amount=cloud_amount(place,5);
    vec3 sun=atmosphere.sun.xyz;
    float thickness=amount+cloud_amount(place+sun.xz*lighting.clouds.z*0.6,3);
    float lit=exp(-1.3*thickness);
    float rim=pow(max(dot(d,sun),0.0),6.0)*(1.0-amount);
    vec3 q=p+d*reach*0.001;
    vec3 direct=atmosphere.source.rgb*atm_trans(transmittance,q,sun);
    vec3 cloud=direct*(0.08+0.58*lit+0.6*rim*lit)+sky_irradiance(vec3(0,1,0))*(0.15+0.45*lit);
    float cover=1.0-exp(-3.5*amount);
    return vec4(with_fog(cloud,d,reach)*cover,1.0-cover);
}
void main() {
    vec3 d=normalize(atmosphere.forward.xyz+in_screen.x*atmosphere.right.xyz+in_screen.y*atmosphere.up.xyz);
    vec3 l=texture(sky_view,vec3(atm_texel(atm_view_uv(d),textureSize(sky_view,0).xy),0.5)).rgb;
    vec3 p=vec3(0.0,ATM_RADIUS+atmosphere.eye.x,0.0);
    const float radius=0.004625123;
    float angle=acos(clamp(dot(d,atmosphere.sun.xyz),-1.0,1.0));
    float pixel=max(length(fwidth(d)),1e-6);
    float cover=1.0-smoothstep(radius-pixel*0.5,radius+pixel*0.5,angle);
    float mu=sqrt(max(0.0,1.0-pow(angle/radius,2.0)));
    vec3 disc=atmosphere.source.rgb*(0.4+0.6*mu)/(0.8*radius*radius);
    vec3 lights=vec3(0);
    if (!atm_ground(p,d)) lights=min(disc,vec3(60000.0))*cover*atm_trans(transmittance,p,d);
    vec4 cloud=vec4(0,0,0,1);
    if(!atm_ground(p,d)) cloud=layer_cloud(d);
    out_color=vec4(l*cloud.a+lights*cloud.a*cloud.a+cloud.rgb,1.0);
}

#ifdef MSAA_COMPRESS
#undef main
void main() {
    sky_shade();
    out_color.rgb = msaa_compress(out_color.rgb);
}
#endif
