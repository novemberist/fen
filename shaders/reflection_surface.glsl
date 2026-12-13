// Kanal B ist ohne Glanzverdeckung der unveränderte Spiegelanteil. Die negativen normalen Halbwerte
// tragen je 256 Verdeckungsstufen für 120 Stufen der Wurzel des Spiegelanteils.
const uint REFLECTION_SURFACE_FIRST = 0x8400u;
const float REFLECTION_SHARE_STEPS = 119.0;
const float REFLECTION_AO_STEPS = 255.0;

float pack_reflection_surface(float share, float specular_ao) {
    uint share_code = uint(round(sqrt(clamp(share, 0.0, 1.0)) * REFLECTION_SHARE_STEPS));
    uint ao_code = uint(round(specular_ao * REFLECTION_AO_STEPS));
    return unpackHalf2x16(REFLECTION_SURFACE_FIRST + (share_code << 8u) + ao_code).x;
}

vec2 unpack_reflection_surface(float packed) {
    uint code = (packHalf2x16(vec2(packed, 0.0)) & 0xffffu) - REFLECTION_SURFACE_FIRST;
    float root_share = float(code >> 8u) / REFLECTION_SHARE_STEPS;
    return vec2(root_share * root_share, float(code & 0xffu) / REFLECTION_AO_STEPS);
}
