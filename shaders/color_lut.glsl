// SDR-sRGB-Codewerte, trilineare Koordinate auf Texelmitten. Keine neutrale Hilfstextur.
vec3 sample_color_looks(vec3 s, sampler3D first, sampler3D second, vec4 settings, vec2 offsets) {
    s = clamp(s, vec3(0.0), vec3(1.0));
    vec3 a = s;
    vec3 b = s;
    if (settings.x > 0.0)
        a = textureLod(first, (clamp(s + offsets.x, 0.0, 1.0) * (settings.x - 1.0) + 0.5) / settings.x, 0.0).rgb;
    if (settings.y < 0.0) b = a; // Gleiche Kennung: genau eine Abfrage.
    else if (settings.y > 0.0)
        b = textureLod(second, (clamp(s + offsets.y, 0.0, 1.0) * (settings.y - 1.0) + 0.5) / settings.y, 0.0).rgb;
    return mix(s, mix(a, b, settings.z), settings.w);
}

vec3 sample_color_looks(vec3 s, sampler3D first, sampler3D second, vec4 settings) {
    return sample_color_looks(s, first, second, settings, vec2(0.0));
}
