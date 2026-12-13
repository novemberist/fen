// Dieselbe bilineare Richtungsabfrage wie supply_radiance; gleichflächiger Raster, Azimut umlaufend.
vec3 world_radiance(vec3 d) {
    // Am Pol ist der Azimut frei; atan(0,0) ist undefiniert. Wie auf der CPU Azimut null wählen.
    float horizontal=(d.x==0.0 && d.z==0.0)?1.0:d.x;
    float x=fract(atan(d.z,horizontal)/6.28318530718)*32.0-0.5;
    float y=clamp((1.0-d.y)*8.0-0.5,0.0,15.0);
    int ix=int(floor(x)), iy=int(floor(y));
    float fx=fract(x),fy=fract(y);
    int jx=(ix+33)%32; ix=(ix+32)%32;
    int jy=min(iy+1,15);
    return mix(mix(WORLD_TABLE[ix+32*iy].rgb,WORLD_TABLE[jx+32*iy].rgb,fx),
               mix(WORLD_TABLE[ix+32*jy].rgb,WORLD_TABLE[jx+32*jy].rgb,fx),fy);
}
