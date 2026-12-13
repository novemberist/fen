// Randtexel RGBA null. Der Sampler begrenzt nur die border-Achsen auf die Kante;
// alle anderen Achsen behalten ihren Hardware-Randmodus. flags: U=1, V=2, nearest=4, Mips=8.
// Pro Mip getrennt gewichten: Ein Gewicht nach trilinearer Mischung wäre falsch.
vec4 program_border_level(sampler2D image, vec2 at, uint flags, int level) {
    precise float weight = 1.0;
    // Vollständige Uploadkette: max(1, Basisgröße >> level) je Achse, zuletzt 1×1.
    vec2 size = vec2(textureSize(image, level));
    for (int axis = 0; axis < 2; ++axis) {
        if ((flags & (1u << uint(axis))) == 0u) continue;
        if ((flags & 4u) != 0u) {
            if (at[axis] < 0.0 || at[axis] >= 1.0) weight = 0.0;
        } else {
            // Begrenzen vor dem Produkt verhindert Überlauf bei endlichen großen UV.
            float u = clamp(at[axis], -1.0, 2.0);
            precise float left = clamp(u * size[axis] + 0.5, 0.0, 1.0);
            precise float right = clamp((1.0 - u) * size[axis] + 0.5, 0.0, 1.0);
            weight = (weight * left) * right;
        }
    }
    return textureLod(image, at, float(level)) * weight;
}

// Dieselbe Rechnung für eine Schicht eines Schichtbilds (Programmkarten 1 und 2; der Randweg nimmt nur
// Schichtbilder mit einer Schicht an, die Schicht ist dann 0).
vec4 program_border_level(sampler2DArray image, vec2 at, float layer, uint flags, int level) {
    precise float weight = 1.0;
    vec2 size = vec2(textureSize(image, level).xy);
    for (int axis = 0; axis < 2; ++axis) {
        if ((flags & (1u << uint(axis))) == 0u) continue;
        if ((flags & 4u) != 0u) {
            if (at[axis] < 0.0 || at[axis] >= 1.0) weight = 0.0;
        } else {
            float u = clamp(at[axis], -1.0, 2.0);
            precise float left = clamp(u * size[axis] + 0.5, 0.0, 1.0);
            precise float right = clamp((1.0 - u) * size[axis] + 0.5, 0.0, 1.0);
            weight = (weight * left) * right;
        }
    }
    return textureLod(image, vec3(at, layer), float(level)) * weight;
}

vec4 program_border_sample(sampler2DArray image, vec2 at, float layer, uint flags, float lod) {
    float last = float(textureQueryLevels(image) - 1);
    float chosen = (flags & 8u) != 0u ? clamp(lod, 0.0, last) : 0.0;
    if ((flags & 4u) != 0u)
        return program_border_level(image, at, layer, flags, int(floor(chosen + 0.5)));
    int lower = int(floor(chosen));
    precise vec4 a = program_border_level(image, at, layer, flags, lower);
    if (chosen == float(lower)) return a;
    precise vec4 b = program_border_level(image, at, layer, flags, min(lower + 1, int(last)));
    precise float fraction = chosen - float(lower);
    return a * (1.0 - fraction) + b * fraction;
}

vec4 program_border_sample(sampler2D image, vec2 at, uint flags, float lod) {
    float last = float(textureQueryLevels(image) - 1);
    float chosen = (flags & 8u) != 0u ? clamp(lod, 0.0, last) : 0.0;
    if ((flags & 4u) != 0u)
        return program_border_level(image, at, flags, int(floor(chosen + 0.5)));
    int lower = int(floor(chosen));
    precise vec4 a = program_border_level(image, at, flags, lower);
    if (chosen == float(lower)) return a;
    precise vec4 b = program_border_level(image, at, flags, min(lower + 1, int(last)));
    precise float fraction = chosen - float(lower);
    return a * (1.0 - fraction) + b * fraction;
}
