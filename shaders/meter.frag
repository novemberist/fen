#version 450

// Belichtungsmessung, erster Schritt: verkleinert das Bild der Szene auf ein grobes Raster und schreibt je Feld den
// Mittelwert des Logarithmus der Helligkeit. Der Logarithmus sorgt dafür, dass wenige sehr helle Stellen (die Sonne,
// ein Glanzlicht) die Messung nicht beherrschen.
layout(location = 0) in vec2 in_screen;
layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D scene;

layout(set = 3, binding = 0) uniform Meter {
    vec4 settings;      // x, y: Größe eines Felds des Rasters in Texturkoordinaten
} meter;

void main() {
    vec2 uv = vec2(in_screen.x * 0.5 + 0.5, 0.5 - in_screen.y * 0.5);
    float sum = 0.0;
    // Sechzehn Stichproben, gleichmäßig über das Feld verteilt.
    for (int x = 0; x < 4; x++) {
        for (int y = 0; y < 4; y++) {
            vec2 at = uv + (vec2(x, y) + 0.5) * 0.25 * meter.settings.xy - 0.5 * meter.settings.xy;
            vec3 color = max(texture(scene, at).rgb, vec3(0.0));
            if(meter.settings.z>0.0) {
                color*=meter.settings.z;
                sum+=log(max(dot(color,vec3(0.2126,0.7152,0.0722)),1e-10));
            } else {
            sum += log(max(dot(color, vec3(0.2126, 0.7152, 0.0722)), 1e-4));
            }
        }
    }
    out_color = vec4(vec3(sum / 16.0), 1.0);
}
