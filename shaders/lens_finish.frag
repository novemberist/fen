#version 450
// Später Abschluss: Blickwirkungen, Verzerrung/Farbversatz, Rand, Korn; Linien und HUD folgen danach.
layout(location=0) in vec2 in_screen;
layout(location=0) out vec4 out_color;
layout(set=2,binding=0) uniform sampler2D image;
layout(set=2,binding=1) uniform sampler2D softened;
layout(set=2,binding=2) uniform sampler2D held;
layout(set=3,binding=0) uniform Lens {
    vec4 strength; // Blur, Nachbild, Korn, Aberration
    vec4 detail;   // Korngröße, Farbanteil, Seitenverhältnis, inverse Zielhöhe
    uvec4 phase;   // Spielschritt unten/oben, fester Seed, frei
    vec4 border;   // Stärke, innen, außen, Verzerrung
    vec4 border_color; // lineare Randfarbe
} lens;
uint hash32(uint h) {
    h ^= h >> 16; h *= 0x7feb352du;
    h ^= h >> 15; h *= 0x846ca68bu;
    return h ^ (h >> 16);
}
float lattice(ivec2 p, uint channel) {
    uint h = hash32(uint(p.x) ^ hash32(uint(p.y)) ^ hash32(lens.phase.x)
                  ^ hash32(lens.phase.y + lens.phase.z + channel));
    return (float(h >> 8) + 0.5) / 16777216.0 - 0.5;
}
float noise_at(vec2 p, uint channel) {
    ivec2 cell = ivec2(floor(p));
    vec2 f = fract(p); f = f*f*(3.0-2.0*f);
    return mix(mix(lattice(cell,channel), lattice(cell+ivec2(1,0),channel), f.x),
               mix(lattice(cell+ivec2(0,1),channel), lattice(cell+ivec2(1,1),channel), f.x), f.y);
}
vec3 scene_at(vec2 uv) {
    // Verzerrte Proben außerhalb sind schwarz; ohne Verzerrung (Betrag 0) begrenzt der Clamp darunter.
    if (lens.border.w != 0.0 && (any(lessThan(uv,vec2(0.0))) || any(greaterThan(uv,vec2(1.0)))))
        return vec3(0.0);
    // Explizit bis zur Texelmitte begrenzen: kein Wrap, kein Schwarz außerhalb des Bildes.
    vec2 edge = 0.5 / vec2(textureSize(image,0));
    uv = clamp(uv, edge, 1.0-edge);
    vec3 c = texture(image,uv).rgb;
    if (lens.strength.x > 0.0) c = mix(c,texture(softened,uv).rgb,lens.strength.x);
    if (lens.strength.y > 0.0) c = mix(c,texture(held,uv).rgb,lens.strength.y);
    return c;
}
vec3 encode_srgb(vec3 c) {
    return mix(12.92*c,1.055*pow(c,vec3(1.0/2.4))-0.055,step(vec3(0.0031308),c));
}
void main() {
    vec2 uv = vec2(in_screen.x*0.5+0.5,0.5-in_screen.y*0.5);
    // Kreis in Zielpixeln, auf die Ecke normiert; gleiche Normierung für beide Spielerwirkungen.
    vec2 radial_position = (uv-0.5)*vec2(lens.detail.z,1.0);
    float r = length(radial_position)/length(0.5*vec2(lens.detail.z,1.0));
    vec2 source = uv;
    if (lens.border.w != 0.0) source = 0.5+(uv-0.5)*(1.0+lens.border.w*r*r);
    vec3 c = scene_at(source);
    if (lens.strength.w > 0.0) {
        vec2 radial = (uv-0.5)*vec2(lens.detail.z,1.0);
        float radius = length(radial);
        // Radius relativ zur Ecke; quadratischer Betrag, höchstens 1 % der Bildhöhe je Kanal.
        float corner = length(0.5*vec2(lens.detail.z,1.0));
        float amount = 0.008*lens.strength.w*pow(min(radius/corner,1.0),2.0);
        vec2 shift = radial/max(radius,1e-8)*amount/vec2(lens.detail.z,1.0);
        if (amount > 0.0) {
            // Drei weich gewichtete Proben pro versetztem Kanal, Grün bleibt unverändert.
            c.r = 0.25*scene_at(source-shift*0.75).r + 0.5*scene_at(source-shift).r
                + 0.25*scene_at(source-shift*1.25).r;
            c.b = 0.25*scene_at(source+shift*0.75).b + 0.5*scene_at(source+shift).b
                + 0.25*scene_at(source+shift*1.25).b;
        }
    }
    float border_weight = 0.0;
    // Rand nach dem vollständigen Nachbild und Farbversatz: kein eingefrorener oder versetzter Verletzungsrand.
    if (lens.border.x > 0.0) {
        border_weight = lens.border.x*smoothstep(lens.border.y,lens.border.z,r);
        c = mix(c,lens.border_color.rgb,border_weight);
    }
    c = clamp(c,0.0,1.0);
    if (border_weight > 0.0) {
        // Quantisierung des Rands schützen; durchgereichte Pixel bekommen kein zweites Dither.
        // Das Dither der Szene trägt den Anteil (1-Gewicht), dieses nur die Randfarbe.
        uint h = hash32(uint(gl_FragCoord.x) ^ hash32(uint(gl_FragCoord.y)+7919u));
        float dither = ((float(h >> 8)+0.5)/16777216.0-0.5)/255.0;
        vec3 code = clamp(encode_srgb(c)+border_weight*dither,0.0,1.0);
        c = mix(code/12.92,pow((code+0.055)/1.055,vec3(2.4)),step(vec3(0.04045),code));
    }
    if (lens.strength.z > 0.0) {
        vec3 code = encode_srgb(c);
        float y = dot(code,vec3(0.2126,0.7152,0.0722));
        float weight = 4.0*y*(1.0-y);
        vec2 p = gl_FragCoord.xy/lens.detail.x;
        float mono = noise_at(p,0u);
        vec3 n = vec3(mono);
        if (lens.detail.y > 0.0)
            n = mix(n,vec3(noise_at(p,1u),noise_at(p,2u),noise_at(p,3u)),lens.detail.y);
        // Codewertmaß über die Ableitung nach linear übertragen; additiv bleibt auch die Energie mittelwertfrei.
        vec3 inverse_slope = mix(vec3(1.0/12.92), (2.4/1.055)*pow(max(c,vec3(0.0031308)),
                                vec3(1.0-1.0/2.4)), step(vec3(0.0031308),c));
        // Symmetrischer Spielraum verhindert den Aufhellungsbias eines einseitigen Clamps.
        vec3 amplitude = min(0.12*lens.strength.z*weight*inverse_slope,2.0*min(c,1.0-c));
        float shared_amplitude = min(amplitude.r,min(amplitude.g,amplitude.b));
        amplitude = mix(vec3(shared_amplitude),amplitude,lens.detail.y);
        c = clamp(c+n*amplitude,0.0,1.0);
    }
    out_color = vec4(c,1.0);
}
