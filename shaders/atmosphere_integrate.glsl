// Quellterm und exakte Integration eines stückweise konstanten Segments.
vec3 atm_source(vec3 p, vec3 d, sampler3D transmittance, sampler3D multiple) {
    vec3 ext,r,m;
    atm_medium(p,ext,r,m);
    float mu=dot(normalize(p),atmosphere.sun.xyz);
    vec2 uv=vec2(mu*0.5+0.5,sqrt(clamp((length(p)-ATM_RADIUS)/100.0,0.0,1.0)));
    vec3 higher=texture(multiple,vec3(atm_texel(uv,textureSize(multiple,0).xy),0.5)).rgb;
    return ATM_PI*atmosphere.source.rgb*((r*atm_ray_phase(dot(d,atmosphere.sun.xyz))+m*atm_mie_phase(dot(d,atmosphere.sun.xyz)))*atm_trans(transmittance,p,atmosphere.sun.xyz)+(r+m)*higher*atmosphere.eye.w);
}
void atm_step(vec3 p, vec3 d, float ds, sampler3D transmittance, sampler3D multiple, inout vec3 radiance, inout vec3 transmission) {
    vec3 ext,r,m;
    atm_medium(p,ext,r,m);
    radiance += transmission*atm_source(p,d,transmittance,multiple)*atm_weight(ext,ds);
    transmission *= exp(-ext*ds);
}
