#version 450

// Decals, zweiter Teil: Für jeden Bildpunkt im Quader eines Decals wird aus der Tiefe der Szene der Ort bestimmt,
// der dort zu sehen ist. Liegt er im Quader, bekommt er das Bild aufgelegt: entweder als Farbe, die das Licht der
// Szene annimmt (Sonne mit Schatten und Wolken, Himmel, Lampen), oder als Abdunkeln dessen, was schon da ist.
// Übersetzt wird die Datei zweimal, einmal mit -DMULTIPLY für die zweite Mischart.
//
// Domäne Decal des Materialsystems: Mit -DMATERIAL kommt das Aussehen aus einer .material: Farbbild oder
// gebackener Satz (Farbe, Normalen- und Oberflächenkarte), Faktoren und das Farbprogramm (Interpreter aus
// uv_program.glsl) mit den Ausgängen Farbe, Deckkraft, Eigenleuchten, Rauheit, Metall und Normale. Mit -DMATERIAL
// -DDBUFFER schreibt der Shader statt eines Bildes die drei Schichten vor dem Licht (Farbe, Normale in der Welt,
// Rauheit und Metall; je vormultipliziert mit der Deckkraft im Alpha), die mesh.frag dann an seinem Bildpunkt liest
// (wie Unreals DBuffer-Decals).
layout(location = 0) flat in int in_decal;
layout(location = 0) out vec4 out_color;
#ifdef DBUFFER
layout(location = 1) out vec4 out_normal;
layout(location = 2) out vec4 out_rough;
#endif

layout(set = 2, binding = 0) uniform sampler2D depth_map;
layout(set = 2, binding = 1) uniform sampler2D surface_map;
layout(set = 2, binding = 2) uniform sampler2DShadow shadow_map;
layout(set = 2, binding = 3) uniform sampler2D image;
#ifdef MATERIAL
// Normalen- und Oberflächenkarte des gebackenen Satzes (ohne Satz die flache bzw. die weiße) und die Programmkarten 1
// und 2 der sample-Knoten (ohne Karte irgendein Bild, das kein Programm liest).
layout(set = 2, binding = 4) uniform sampler2D normal_image;
layout(set = 2, binding = 5) uniform sampler2D surface_image;
// Programmkarten 1 und 2 als Schichtbilder wie in mesh.frag (`sample` nennt Platz + 4 · Schicht).
layout(set = 2, binding = 6) uniform sampler2DArray program_map_1;
layout(set = 2, binding = 7) uniform sampler2DArray program_map_2;
#define DECAL_SAMPLERS 8
#else
#define DECAL_SAMPLERS 4
#endif

#ifdef ATMOSPHERE
layout(std430, set = 2, binding = DECAL_SAMPLERS + 2)
#else
layout(std430, set = 2, binding = DECAL_SAMPLERS)
#endif
readonly buffer Decals {
    vec4 value[];
} decals;

// Lichter und ihr Gitter (Aufbau in src/scene/light_cells.f90).
#ifdef ATMOSPHERE
layout(std430, set = 2, binding = DECAL_SAMPLERS + 3)
#else
layout(std430, set = 2, binding = DECAL_SAMPLERS + 1)
#endif
readonly buffer LightData {
    float value[];
} light_data;

#ifdef ATMOSPHERE
#define AIR_BINDING DECAL_SAMPLERS
#define AIR_UNIFORM 2
#endif
#define WORLD_BINDING (DECAL_SAMPLERS + 4)
#include "lighting.glsl"
#include "lamps.glsl"
#include "diffuse.glsl"

layout(set = 3, binding = 1) uniform Decal {
    vec4 lens;          // x nah, y fern, zw: Größe des Bildes in Bildpunkten
} decal_view;

#ifdef MATERIAL
#define UV_PROGRAM_FULL
// clip und projection scheitern in Decals (keine Bildschirmlage im Block), screen-uv und vertex-color gibt es.
#define UV_PROGRAM_NO_CLIP
// Der Vorrat aller Programme (uv_program_pool%gpu_words) hinter den übrigen Speicher-Buffern.
#ifdef ATMOSPHERE
layout(std430, set = 2, binding = DECAL_SAMPLERS + 5)
#else
layout(std430, set = 2, binding = DECAL_SAMPLERS + 2)
#endif
readonly buffer UvPrograms {
    uvec4 word[];
} uv_programs;

// Das Material einer Gruppe von Decals (src/render/renderer.f90, decal_look_uniforms; je Gruppe dasselbe).
#ifdef ATMOSPHERE
layout(set = 3, binding = 3)
#else
layout(set = 3, binding = 2)
#endif
uniform DecalLook {
    // x: Platz des Farbprogramms (1..256, 0 keins); y frei; z: Randbits der sample-Plätze wie UvDraw.color.z;
    // w: Bits 0 Farbe, 1 Rauheit und Metall, 2 Normale (Schichten vor dem Licht), 3 nur Eigenleuchten (Nachgang eines
    // Decals mit Schichten), 4 Normalenkarte des Satzes, 5 Oberflächenkarte des Satzes.
    uvec4 program;
    vec4 clocks[4];     // die 16 Materialuhren dieses Bildes
    vec4 params[4];     // param 0..3 des Materials
    vec4 surface;       // x Rauheit, y Metall (Faktoren wie surface rough=, metal=)
    vec4 emission;      // rgb Eigenleuchten (surface emission=)
} look;

uvec4 uv_program_word(uint index) {
    return uv_programs.word[index];
}

float uv_program_clock(uint clock) {
    return look.clocks[(clock & 15u) / 4u][clock & 3u];
}

vec4 uv_program_param(uint k) {
    return look.params[k & 3u];
}

vec4 uv_program_dyn(uint k) {
    return vec4(0.0);
}

// Decals haben weder Würfel noch Szenentiefe, Attribute oder Modellmatrix: kein gültiges Programm liest sie hier
// (das Anwenden weist solche Materialien ab); feste Werte.
vec4 uv_program_cube(uint slot, vec3 direction) {
    return vec4(0.0);
}

vec4 uv_program_cube_bias(uint slot, vec3 direction, float bias_value) {
    return vec4(0.0);
}

vec4 uv_program_scene_depth(vec2 at) {
    return vec4(0.0);
}

float uv_program_scene_distance() {
    return 0.0;
}

vec4 uv_program_attribute(uint k) {
    return vec4(0.0);
}

mat3 uv_program_model() {
    return mat3(0.0);
}

// map 0 ist das Farbbild des Decals (der gebackene Satz), an der Koordinate des Decals.
vec2 decal_uv;
vec4 uv_program_map_texel(uint map) {
    return map == 0u ? texture(image, decal_uv) : vec4(0.0);
}

vec4 uv_program_sample(uint map, vec2 at);

#include "uv_program.glsl"
#include "program_border.glsl"

vec4 uv_program_sample(uint map, vec2 at) {
    uint slot = map & 3u;
    float layer = float(map >> 2u);
    uint flags = (look.program.z >> (4u * min(slot, 2u))) & 15u;
    if ((flags & 3u) != 0u) {
        if (slot == 1u)
            return program_border_sample(program_map_1, at, layer, flags, textureQueryLod(program_map_1, at).x);
        if (slot == 2u)
            return program_border_sample(program_map_2, at, layer, flags, textureQueryLod(program_map_2, at).x);
        return program_border_sample(image, at, flags, textureQueryLod(image, at).x);
    }
    switch (slot) {
    case 1u: return texture(program_map_1, vec3(at, layer));
    case 2u: return texture(program_map_2, vec3(at, layer));
    default: return texture(image, at);
    }
}

// Das Aussehen am Ort des Bildpunkts: paint (Farbe samt Deckkraft, noch ohne die Farbe des Decals), glow
// (Eigenleuchten), rough und metal, die Normale im Tangentenraum des Decals (normal_set: eine Karte oder das Programm
// hat sie gesetzt). uv ist die Koordinate im Bild des Decals, local der Ort im Quader (-0,5..0,5), basis die Spalten
// T, B, N des Decals in der Welt, n die Normale der Fläche darunter.
void decal_material(vec2 uv, vec3 local, vec3 world, vec3 n, mat3 basis, out vec4 paint, out vec3 glow,
                    out float rough, out float metal, out vec3 normal_t, out bool normal_set) {
    decal_uv = uv;
    paint = texture(image, uv);
    glow = look.emission.rgb;
    rough = look.surface.x;
    metal = look.surface.y;
    normal_t = vec3(0.0, 0.0, 1.0);
    normal_set = false;
    if ((look.program.w & 32u) != 0u) {
        vec4 mapped = texture(surface_image, uv);
        rough *= mapped.g;
        metal *= mapped.b;
    }
    if ((look.program.w & 16u) != 0u) {
        normal_t = texture(normal_image, uv).xyz * 2.0 - 1.0;
        normal_set = true;
    }
    if (look.program.x == 0u) return;
    UvProgramInputs given;
    given.uv[0] = uv;
    given.uv[1] = uv;
    given.uv[2] = uv;
    given.color = vec4(1.0);
    given.normal = n;
    given.view = world - lighting.camera_position.xyz;
    given.vertex[0] = vec4(0.0);
    given.vertex[1] = vec4(0.0);
    given.vertex[2] = vec4(0.0);
    given.vertex[3] = vec4(0.0);
    given.vertex_bad = 0u;
    given.basis = basis;
    given.basis_bad = false;
    given.base_color = vec4(1.0);
    given.clip = vec4(0.0);       // nie gelesen: UV_PROGRAM_NO_CLIP
    given.projection = vec4(0.0);
    given.scene_depth_bad = true;
    given.object = local;
    given.world = world;
    given.world_normal = n;
    // Decals haben keine Eckpunktfarbe (fest weiß); die Bildschirm-UV aus der Bildgröße der Decal-Ansicht.
    given.vertex_color = vec4(1.0);
    given.screen_uv = gl_FragCoord.xy / decal_view.lens.zw;
    given.shading_normal = n;
    given.light = vec3(0.0);
    vec4 r0, r1, r2, r3, r4, r5, r6, r7;
    uint bad, head;
    uv_program_execute(look.program.x, given, r0, r1, r2, r3, r4, r5, r6, r7, bad, head);
    for (uint k = 0u; k < 4u; k++) {
        uint kind = (head >> (8u * k + 3u)) & 31u;
        if ((kind < UV_OUT_ALBEDO || kind > UV_OUT_EMISSION) && kind != UV_OUT_SURFACE && kind != UV_OUT_NORMAL) continue;
        bool failed;
        vec4 value = uv_program_output((head >> (8u * k)) & 7u, kind, r0, r1, r2, r3, r4, r5, r6, r7, bad, failed);
        if (kind == UV_OUT_ALBEDO) {
            paint = value;
        } else if (kind == UV_OUT_EMISSION) {
            glow = value.rgb;
        } else if (kind == UV_OUT_SURFACE) {
            // w nennt die gesetzten Anteile (1 Rauheit, 2 Metall, 4 Deckkraft); gescheitert 0, dann bleibt alles.
            uint parts = uint(clamp(value.w, 0.0, 7.0));
            if ((parts & 1u) != 0u) rough = value.x;
            if ((parts & 2u) != 0u) metal = value.y;
            if ((parts & 4u) != 0u) paint.a = clamp(value.z, 0.0, 1.0);
        } else if (dot(value.xyz, value.xyz) > 1e-12) {
            normal_t = value.xyz;
            normal_set = true;
        }
    }
}
#endif

vec3 unpack_normal(vec2 packed) {
    vec2 f = packed * 2.0 - 1.0;
    vec3 n = vec3(f.x, 1.0 - abs(f.x) - abs(f.y), f.y);
    float t = clamp(-n.y, 0.0, 1.0);
    n.x += n.x >= 0.0 ? -t : t;
    n.z += n.z >= 0.0 ? -t : t;
    return normalize(n);
}

// Licht der Punktlichter und Strahler auf einer stumpfen Fläche am Punkt, ohne ihre Schatten.
vec3 lamps_on(vec3 position, vec3 n) {
    int base, records;
    int count = lamp_count(position, base, records);
    vec3 total = vec3(0.0);
    for (int i = 0; i < count; i++) {
        vec3 toward;
        int record = lamp_record(base, records, i);
        vec3 glow = lamp_light(record, position, 1.0, toward);
        // Ohne Einfallswinkel gilt die Fläche als zugewandt.
        total += glow * (lamp_no_incidence(record) ? 1.0 : max(dot(n, toward), 0.0));
    }
    return total;
}

// Stumpfer Anteil eines Lichts aus Richtung l nach dem Diffusmodell der Welt (lighting.counts.y), für Farbe rho, ohne
// Kosinus: Lambert wäre rho. Decals haben keine eigene Rauheit und keinen Glanz; sie nehmen die Rauheit der Fläche
// darunter (aus deren Glätte im zweiten Farbziel), damit Fleck und Wand gleich schattiert sind.
vec3 diffuse_of(vec3 rho, vec3 n, vec3 v, vec3 l, float roughness) {
    float n_dot_l = dot(n, l);
    if (n_dot_l <= 0.0) return vec3(0.0);
    vec3 h = normalize(v + l);
    return diffuse_reflectance(lighting.counts.y, rho, n_dot_l, max(dot(n, v), 1e-4), dot(l, v), max(dot(l, h), 0.0),
                               max(dot(n, h), 0.0), roughness);
}

// Dasselbe wie lamps_on, mit dem Diffusmodell der Welt statt Lambert; die Farbe steckt schon darin.
vec3 lamps_on_paint(vec3 rho, vec3 position, vec3 n, vec3 v, float roughness) {
    int base, records;
    int count = lamp_count(position, base, records);
    vec3 total = vec3(0.0);
    for (int i = 0; i < count; i++) {
        vec3 toward;
        int record = lamp_record(base, records, i);
        vec3 glow = lamp_light(record, position, 1.0, toward);
        // Ohne Einfallswinkel rechnet das Modell wie auf einer zugewandten Fläche.
        bool flat_incidence = lamp_no_incidence(record);
        vec3 shade_normal = flat_incidence ? toward : n;
        total += glow * diffuse_of(rho, shade_normal, v, toward, roughness)
                 * (flat_incidence ? 1.0 : max(dot(n, toward), 0.0));
    }
    return total;
}

void main() {
    vec2 uv = gl_FragCoord.xy / decal_view.lens.zw;
    float depth = texture(depth_map, uv).r;
#ifdef DBUFFER
    // Vor dem Licht gibt es noch keine Normalen der Szene: die Normale der Fläche aus der Tiefe vorweg (Ableitungen
    // des Orts über die Nachbarn, deshalb vor dem ersten discard).
    vec2 screen_early = vec2(uv.x * 2.0 - 1.0, 1.0 - uv.y * 2.0);
    float along_early = decal_view.lens.x * decal_view.lens.y
                        / (decal_view.lens.y - depth * (decal_view.lens.y - decal_view.lens.x));
    vec3 ray_early = lighting.view_forward.xyz + screen_early.x * lighting.view_right.xyz
                     + screen_early.y * lighting.view_up.xyz;
    vec3 place_early = lighting.camera_position.xyz + ray_early * along_early;
    vec3 geometric = cross(dFdy(place_early), dFdx(place_early));
#endif
    if (depth >= 1.0) discard;
    vec2 screen = vec2(uv.x * 2.0 - 1.0, 1.0 - uv.y * 2.0);
    float distance_along = decal_view.lens.x * decal_view.lens.y
                           / (decal_view.lens.y - depth * (decal_view.lens.y - decal_view.lens.x));
    vec3 ray = lighting.view_forward.xyz + screen.x * lighting.view_right.xyz + screen.y * lighting.view_up.xyz;
    vec4 position = vec4(lighting.camera_position.xyz + ray * distance_along, 1.0);

    int base = in_decal * 8;
    vec3 local = vec3(dot(decals.value[base], position), dot(decals.value[base + 1], position),
                      dot(decals.value[base + 2], position));
    if (any(greaterThan(abs(local), vec3(0.5)))) discard;

    vec4 settings = decals.value[base + 7];
#ifndef MATERIAL
    vec4 paint = texture(image, local.xz + 0.5) * decals.value[base + 6];
#endif
    // Die Projektionsachse des Decals in der Welt: die zweite Spalte der Matrix Quader nach Welt.
    vec3 axis = normalize(vec3(decals.value[base + 3].y, decals.value[base + 4].y, decals.value[base + 5].y));
#ifdef DBUFFER
    vec4 surface = vec4(0.0);
    vec3 n = dot(geometric, geometric) > 1e-20 ? normalize(geometric) : -normalize(ray);
    if (dot(n, ray) > 0.0) n = -n;
#else
    vec4 surface = texture(surface_map, uv);
    vec3 n = unpack_normal(surface.rg);
#endif
#ifdef MATERIAL
    // Das Bild des Decals liegt in der Ebene seiner x- und z-Achse; seine Normale ist die Projektionsachse, zur Fläche
    // hin gewendet, B zeigt wie bei glTF-Tangenten zum oberen Bildrand.
    vec3 tangent = normalize(vec3(decals.value[base + 3].x, decals.value[base + 4].x, decals.value[base + 5].x));
    vec3 facing = dot(n, axis) < 0.0 ? -axis : axis;
    mat3 basis = mat3(tangent, cross(facing, tangent), facing);
    vec4 paint;
    vec3 glow, normal_t;
    float rough, metal;
    bool normal_set;
    decal_material(local.xz + 0.5, local, position.xyz, n, basis, paint, glow, rough, metal, normal_t, normal_set);
    paint *= decals.value[base + 6];
#endif
    // Flächen, die der Projektion nicht zugewandt sind, bleiben frei; zu den Enden der Tiefe und in die Ferne
    // läuft das Bild weich aus.
    float weight = paint.a * settings.x * smoothstep(settings.y, settings.y + 0.15, abs(dot(n, axis)))
                   * smoothstep(0.5, 0.38, abs(local.y));
    if (weight <= 0.002) discard;
#ifdef DBUFFER
    // Drei Schichten, je vormultipliziert, Alpha die Deckung (gemischt mit ONE, ONE_MINUS_SRC_ALPHA; Alpha bleibt
    // der Rest, durch den die Fläche selbst sieht). Was das Material nicht schreibt, deckt nichts.
    uint writes = look.program.w;
    out_color = (writes & 1u) != 0u ? vec4(paint.rgb * weight, weight) : vec4(0.0);
    vec3 world_normal = normalize(basis * normal_t);
    out_normal = (writes & 4u) != 0u ? vec4((world_normal * 0.5 + 0.5) * weight, weight) : vec4(0.0);
    out_rough = (writes & 2u) != 0u
                ? vec4(clamp(rough, 0.05, 1.0) * weight, clamp(metal, 0.0, 1.0) * weight, 0.0, weight) : vec4(0.0);
    return;
#endif
#ifdef MULTIPLY
    out_color = vec4(mix(vec3(1.0), paint.rgb, weight), 1.0);
#else
#ifdef MATERIAL
    // Eigenleuchten kommt zum Bild dazu; der Dunst schwächt es nur ab (wie Addierendes in mesh.frag).
    vec3 to_glow = position.xyz - lighting.camera_position.xyz;
#ifdef ATMOSPHERE
    vec3 glow_clear = air_transmission(to_glow);
#else
    vec3 glow_clear = vec3(fog_clear(length(to_glow)));
#endif
    // Ein Decal mit Schichten vor dem Licht zeichnet hier nur noch sein Eigenleuchten.
    if ((look.program.w & 8u) != 0u) {
        vec3 only = glow * glow_clear;
        out_color = vec4(only * weight, 0.0);
        return;
    }
#endif
    vec3 to_sun = lighting.sun_direction.xyz;
    float sun_shadow_strength=lighting.shadow_settings.y;
    vec3 lit;
    if (lighting.counts.y == DIFFUSE_FIXED) {
        // Feste Pipeline (wie mesh.frag): Summe der Lichter in Bildschirmwerten, jedes einzeln auf 1 begrenzt,
        // die Summe auf 2; das Bild ist die Farbe des Decals (Bildschirmwert) mal dieser Summe. Sonnenschatten aus
        // einer Probe wie bei den anderen Modellen, ohne Himmel (die feste Pipeline kennt ihn nicht).
        vec3 total = lighting.ambient.rgb + clamp(dot(n, to_sun), 0.0, 1.0) * lighting.sun_color.rgb
                     * mix(1.0, sun_tap(position.xyz + n * 0.05), sun_shadow_strength) * cloud_shadow(position.xyz);
        int lamp_base, lamp_records;
        int lamps = lamp_count(position.xyz, lamp_base, lamp_records);
        for (int i = 0; i < lamps; i++) {
            vec3 toward;
            int record = lamp_record(lamp_base, lamp_records, i);
            total += lamp_light_fixed(record, position.xyz, n, toward);
        }
        lit = fixed_srgb_decode(fixed_srgb_encode(paint.rgb) * clamp(total, 0.0, 2.0));
        lit = with_fog(lit, normalize(ray), length(position.xyz - lighting.camera_position.xyz));
    } else if (lighting.counts.y == DIFFUSE_LAMBERT) {
    vec3 light = lighting.sun_color.rgb * max(dot(n, to_sun), 0.0) * mix(1.0, sun_tap(position.xyz + n * 0.05), sun_shadow_strength)
                 * cloud_shadow(position.xyz) + lighting.ambient.rgb + lamps_on(position.xyz, n);
    if (lighting.sky_zenith.w > 0.5) light += sky_irradiance(n);
    lit = with_fog(paint.rgb * light, normalize(ray), length(position.xyz - lighting.camera_position.xyz));
    } else {
        // Andere Diffusmodelle nur für das direkte Licht; Umgebung und Himmel bleiben wie bei Lambert.
        vec3 v = -normalize(ray);
        float roughness = clamp(1.0 - surface.a, 0.05, 1.0);
        vec3 around = lighting.ambient.rgb;
        if (lighting.sky_zenith.w > 0.5) around += sky_irradiance(n);
        vec3 shaded = paint.rgb * around + lamps_on_paint(paint.rgb, position.xyz, n, v, roughness)
                      + lighting.sun_color.rgb * diffuse_of(paint.rgb, n, v, to_sun, roughness) * max(dot(n, to_sun), 0.0)
                        * mix(1.0, sun_tap(position.xyz + n * 0.05), sun_shadow_strength) * cloud_shadow(position.xyz);
        lit = with_fog(shaded, normalize(ray), length(position.xyz - lighting.camera_position.xyz));
    }
#ifdef MATERIAL
    lit += glow * glow_clear;
#endif
    out_color = vec4(lit * weight, weight);
#endif
}
