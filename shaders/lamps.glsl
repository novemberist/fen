// Punktlichter und Strahler aus dem Gitter über dem Boden (Aufbau in src/scene/light_cells.f90), für jeden Shader,
// der mit ihnen rechnet: Flächen, Dunst, Decals. Einzubinden nach lighting.glsl, dem Speicher-Buffer light_data und
// der Schattenkarte shadow_map (die Bindungen legt jeder Shader selbst fest).

// Fertige Liste wählen. Unterkante, Datensatzanfang, Modus und Weitzahl kommen aus Uniforms.
// Nur bei gemischten Schicht-/Säulenlichtern und leerer Schichtzelle ist ein zweiter Kopf nötig.
int lamp_count(vec3 position, out int base, out int records) {
    const int side = 64;
    ivec2 cell = ivec2(floor((position.xz - lighting.light_cells.xy) / lighting.light_cells.z));
    records = lighting.counts.z;
    base = 8;
    if (lighting.counts.x <= 0 || cell.x < 0 || cell.y < 0 || cell.x >= side || cell.y >= side) return 0;
    int mode = (lighting.counts.w >> 4) & 3;
    int wide = lighting.counts.w & 15;
    if (mode == 0) return wide;
    int column = cell.y * side + cell.x;
    if ((mode & 1) != 0) {
        int layer = int(clamp(floor((position.y - lighting.light_cells.w) / LAYER_HEIGHT),
                              0.0, float(HEIGHT_LAYERS - 1)));
        int head = LIGHT_HEADER_WORDS + (layer * side * side + column) * CELL_HEADER_WORDS;
        int count = floatBitsToInt(light_data.value[head + 1]);
        if (count != 0) {
            base = floatBitsToInt(light_data.value[head]);
            return count;
        }
    }
    if ((mode & 2) != 0) {
        int head = LIGHT_HEADER_WORDS + (HEIGHT_LAYERS * side * side + column) * CELL_HEADER_WORDS;
        int count = floatBitsToInt(light_data.value[head + 1]);
        if (count != 0) {
            base = floatBitsToInt(light_data.value[head]);
            return count;
        }
    }
    return wide;
}

// Kennzeichen eines Lichts (Feld record + 15, als Zahl abgelegt): Bit 1 Einfallswinkel aus, Bit 2 Abfallkurve
// smooth, Bit 4 Lichtwelle (set-light-wave), Bit 8 Röhrenlicht (set-light-tube), Bit 16 in den Lichtkarten gebacken
// (set-light-baked); ab Bit 256 die Lichtebenen, die das Licht auslässt (lamp_reaches). Ohne Angabe 0.
int lamp_flags(int record) {
    return int(light_data.value[record + 15] + 0.5);
}

// Ob das Licht den Einfallswinkel abschaltet: Die Fläche gilt als zugewandt, der Kosinus zählt als 1.
bool lamp_no_incidence(int record) {
    return (lamp_flags(record) & 1) != 0;
}

// Ob das Licht die Abfallkurve smooth nimmt: 1 - 3s² + 2s³ mit s = Abstand/Reichweite, 0 ab der Reichweite, ohne die
// Rundung von UE1. Sonst 1/(1+d²) mit weichem Fenster.
bool lamp_smooth(int record) {
    return (lamp_flags(record) & 2) != 0;
}

// Ob das Licht eine Welle hat: Die Stärke schwankt um die Tiefe mal sin über Abstand und Winkel, mit der Zeit des
// Bildes. Ohne die Angabe bleibt der Zweig aus.
bool lamp_wave(int record) {
    return (lamp_flags(record) & 4) != 0;
}

// Ob das Licht eine Röhre ist: Licht entlang der Strecke vom Ort (Anfang) zum Richtungsfeld (Ende). Eine Strecke der
// Länge 0 rechnet genau wie ein Punktlicht an dieser Stelle.
bool lamp_tube(int record) {
    return (lamp_flags(record) & 8) != 0;
}

// Ob das Licht schon in den Lichtkarten der Flächen steckt: Dann lässt mesh.frag es auf Materialteilen mit Lichtkarte
// aus (Glanz eingeschlossen) und rechnet es nur, wo es keine gibt.
bool lamp_baked(int record) {
    return (lamp_flags(record) & 16) != 0;
}

// Der Vektor vom Punkt zum nächsten Punkt des Lichts; distance_squared ist sein Betragsquadrat. Bei einer Röhre ist
// das der nächste Punkt ihrer Strecke, sonst ihr Ort. to_light ist auch die Richtung des Glanzes: Für eine Röhre
// sitzt das Glanzlicht damit am nächsten Punkt der Strecke (Näherung; eine lange Röhre verschmiert es in Wahrheit
// entlang ihrer Länge).
vec3 lamp_to_light(int record, vec3 position, out float distance_squared) {
    vec3 start = vec3(light_data.value[record], light_data.value[record + 1], light_data.value[record + 2]);
    vec3 to_light = start - position;
    if (lamp_tube(record)) {
        vec3 finish = vec3(light_data.value[record + 8], light_data.value[record + 9], light_data.value[record + 10]);
        vec3 span = finish - start;
        float length_squared = dot(span, span);
        if (length_squared > 1e-12) {
            float along = clamp(dot(position - start, span) / length_squared, 0.0, 1.0);
            to_light = start + span * along - position;
        }
    }
    distance_squared = dot(to_light, to_light);
    return to_light;
}

// Die Abnahme mit dem Abstand: q ist (Abstand/Reichweite)². Beide Kurven enden an der Reichweite.
float lamp_falloff(int record, float q, float distance_squared, float soften) {
    if (lamp_smooth(record)) return 1.0 - q * (3.0 - 2.0 * sqrt(q));
    float window = clamp(1.0 - pow(q, 2.0), 0.0, 1.0);
    return window * window / (soften + distance_squared);
}

// Der Faktor der Lichtwelle, Mittel 1. Über den Abstand schwankt er um distance_depth · sin(Frequenz · Abstand
// − Tempo · Zeit), über den Winkel um die Achse um angle_depth · sin(Zahl · Winkel − Tempo · Zeit). Die Achse ist
// die Strecke einer Röhre, die Kegelachse eines Strahlers, sonst die Hochachse der Welt. Am Ort des Lichts (Winkel
// unbestimmt) zählt der Winkel 0. Tiefen sind 0 bis 1; mit beiden liegt der Faktor zwischen 0 und 3.
float lamp_wave_gain(int record, vec3 toward, float distance) {
    float distance_depth = light_data.value[record + 18];
    float angle_depth = light_data.value[record + 21];
    if (distance_depth == 0.0 && angle_depth == 0.0) return 1.0;
    float time = lighting.light_wave.x;
    float gain = 1.0;
    if (distance_depth != 0.0) {
        gain += distance_depth * sin(light_data.value[record + 16] * distance - light_data.value[record + 17] * time);
    }
    if (angle_depth != 0.0) {
        vec3 axis = vec3(0.0, 1.0, 0.0);
        if (lamp_tube(record)) {
            vec3 span = vec3(light_data.value[record + 8], light_data.value[record + 9], light_data.value[record + 10])
                        - vec3(light_data.value[record], light_data.value[record + 1], light_data.value[record + 2]);
            if (dot(span, span) > 1e-12) axis = normalize(span);
        } else if (light_data.value[record + 7] > 0.5) {
            vec3 aim = vec3(light_data.value[record + 8], light_data.value[record + 9], light_data.value[record + 10]);
            if (dot(aim, aim) > 1e-12) axis = normalize(aim);
        }
        vec3 around = -toward;
        vec3 across = around - dot(around, axis) * axis;
        float angle = 0.0;
        if (dot(across, across) > 1e-12) {
            vec3 helper = abs(axis.y) < 0.99 ? vec3(0.0, 1.0, 0.0) : vec3(1.0, 0.0, 0.0);
            vec3 side = normalize(cross(axis, helper));
            angle = atan(dot(across, cross(axis, side)), dot(across, side));
        }
        gain += angle_depth * sin(light_data.value[record + 19] * angle - light_data.value[record + 20] * time);
    }
    return max(gain, 0.0);
}

// Ob ein Licht der Reihe Lichtebenen auslässt (counts.w Bit 6, light_cells.f90). Nur dann lohnt die
// Prüfung je Licht; sonst wirkt jedes Licht auf jede Entity mit wenigstens einer Ebene.
bool lamp_layers_listed() {
    return (lighting.counts.w & 64) != 0;
}

// Ob das Licht auf eine Entity wirkt, deren Lichtebenen (Bit k-1: Ebene k) um 8 Bit verschoben in shifted stehen
// (lamp_layer_word): wenn sie eine Ebene hat, die das Licht nicht auslässt. Die ausgelassenen Ebenen stehen ab Bit 8
// im Wort der Kennzeichen, das lamp_light ohnehin liest; die Prüfung ist ein AND-NOT ohne weiteren Speicherzugriff.
bool lamp_reaches(int record, uint shifted) {
    return (shifted & ~uint(lamp_flags(record))) != 0u;
}

// Die Lichtebenen einer Entity in der Lage, die lamp_reaches erwartet (einmal je Bildpunkt).
uint lamp_layer_word(uint layers) {
    return (layers & 255u) << 8;
}

// Im inneren Pfad ein Indexzugriff, kein weiterer Kopf, keine Verzweigung oder Listenverschmelzung.
int lamp_record(int base, int records, int i) {
    return records + floatBitsToInt(light_data.value[base + i]) * LIGHT_FLOATS;
}

// Das Licht, das vom gewählten Datensatz am Punkt ankommt (Farbe mal Stärke, 0 außerhalb seiner Reichweite oder
// seines Kegels), ohne Schatten. toward: Richtung zum Licht (Länge 1; bei einer Röhre zum nächsten Punkt der
// Strecke); record ist sein Eintrag (etwa das Feld seiner Schattenkarte in record + 13). soften
// flacht die Abnahme dicht am Licht ab: 1 für Flächen; der Dunst nimmt 4, weil einzelne Proben nahe am Licht sonst
// helle Punkte ergäben (bei smooth gilt die Kurve).
vec3 lamp_light(int record, vec3 position, float soften, out vec3 toward) {
    float distance_squared;
    vec3 to_light = lamp_to_light(record, position, distance_squared);
    float range = light_data.value[record + 3];
    toward = normalize(to_light);
    if (distance_squared >= range * range) return vec3(0.0);
    float attenuation = lamp_falloff(record, distance_squared / (range * range), distance_squared, soften);
    if (light_data.value[record + 7] > 0.5) {
        // Strahler: voll im inneren Kegel, zum äußeren hin weich auf null.
        vec3 aim = vec3(light_data.value[record + 8], light_data.value[record + 9], light_data.value[record + 10]);
        float inside = clamp((dot(-toward, aim) - light_data.value[record + 11]) * light_data.value[record + 12], 0.0, 1.0);
        attenuation *= inside * inside;
    }
    if (lamp_wave(record)) attenuation *= lamp_wave_gain(record, toward, sqrt(distance_squared));
    return vec3(light_data.value[record + 4], light_data.value[record + 5], light_data.value[record + 6]) * attenuation;
}

// Dasselbe für die feste Pipeline (Direct3D 7/8): linearer Abfall max(0, fern − d)/(fern − nah) zwischen Nah- und
// Fernwert (record + 3 ist fern, record + 14 nah), innen nicht auf 1 begrenzt; mit falloff=smooth stattdessen die
// Kurve 1 - 3s² + 2s³ über die Reichweite (dann zählt der Nahwert nicht). Der Beitrag ist in Bildschirmwerten
// clamp(Abfall · n·l, 0, 1) mal Farbe, ohne Schatten; mit incidence=false gilt n·l als 1. Für Punktlichter und
// Strahler (Kegel wie bei lamp_light).
vec3 lamp_light_fixed(int record, vec3 position, vec3 n, out vec3 toward) {
    float distance_squared;
    vec3 to_light = lamp_to_light(record, position, distance_squared);
    float distance = length(to_light);
    float far = light_data.value[record + 3];
    toward = distance > 1e-6 ? to_light / distance : vec3(0.0, 1.0, 0.0);
    if (distance >= far) return vec3(0.0);
    float attenuation;
    if (lamp_smooth(record)) {
        attenuation = lamp_falloff(record, distance * distance / (far * far), distance * distance, 1.0);
    } else {
        float near = light_data.value[record + 14];
        attenuation = max(0.0, far - distance) / max(far - near, 1e-4);
    }
    if (light_data.value[record + 7] > 0.5) {
        vec3 aim = vec3(light_data.value[record + 8], light_data.value[record + 9], light_data.value[record + 10]);
        float inside = clamp((dot(-toward, aim) - light_data.value[record + 11]) * light_data.value[record + 12], 0.0, 1.0);
        attenuation *= inside * inside;
    }
    if (lamp_wave(record)) attenuation *= lamp_wave_gain(record, toward, distance);
    float cosine = lamp_no_incidence(record) ? 1.0 : max(dot(n, toward), 0.0);
    float lit = clamp(attenuation * cosine, 0.0, 1.0);
    return vec3(light_data.value[record + 4], light_data.value[record + 5], light_data.value[record + 6]) * lit;
}

// Ob die Sonne den Punkt erreicht: eine Probe aus der Stufe der Schattenkarte, in der er liegt (1: ja, 0: nein;
// außerhalb aller Stufen und ohne Schatten 1). Für alles, was keine weichen Schatten braucht; Flächen rechnen in
// mesh.frag genauer.
float sun_tap(vec3 position) {
    if (lighting.shadow_settings.x < 0.5) return 1.0;
    for (int k = 0; k < SHADOW_CASCADES; k++) {
        vec4 clip = lighting.shadow_matrix[k] * vec4(position, 1.0);
        vec3 projected = clip.xyz / clip.w;
        if (max(abs(projected.x), abs(projected.y)) > 0.98 || projected.z > 1.0 || projected.z < 0.0) continue;
        vec2 uv = vec2(projected.x * 0.5 + 0.5, 0.5 - projected.y * 0.5) * lighting.shadow_atlas.xy
                  + lighting.shadow_cascade[k].xy;
        return texture(shadow_map, vec3(uv, projected.z - lighting.shadow_cascade[k].w));
    }
    return 1.0;
}
