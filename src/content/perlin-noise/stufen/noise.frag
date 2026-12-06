// Perlins Corona, die sich bewegt: Noise und Turbulenz auf dem Grafikchip.
// shader.html zeigt diesen Shader im ganzen Fenster.

// Gegeben: statt der Tabelle eine Formel für die Zufallszahlen des Gitters.
// Sie gibt für jeden Gitterpunkt einen Gradienten (x, y) und einen Wert (z).
vec3 lattice(vec2 i) {
    vec3 h = fract(sin(vec3(dot(i, vec2(127.1, 311.7)),
                            dot(i, vec2(269.5, 183.3)),
                            dot(i, vec2(419.2, 371.9)))) * 43758.5453);
    return vec3(h.xy * 2.0 - 1.0, h.z - 0.5);
}

// Gegeben: die Farben der Corona, von innen nach außen
vec3 coronaColor(float t) {
    t = clamp(t, 0.0, 1.0) * 5.0;
    if (t < 1.0) return mix(vec3(1.0, 1.0, 0.94), vec3(1.0, 0.84, 0.35), t);
    if (t < 2.0) return mix(vec3(1.0, 0.84, 0.35), vec3(0.94, 0.47, 0.08), t - 1.0);
    if (t < 3.0) return mix(vec3(0.94, 0.47, 0.08), vec3(0.55, 0.12, 0.02), t - 2.0);
    if (t < 4.0) return mix(vec3(0.55, 0.12, 0.02), vec3(0.08, 0.0, 0.0), t - 3.0);
    return mix(vec3(0.08, 0.0, 0.0), vec3(0.0), t - 4.0);
}

// Ab hier schreibst du.

float fade(float t) {
    return t * t * (3.0 - 2.0 * t);
}

float corner(vec2 i, vec2 p) {
    vec3 g = lattice(i);
    return dot(g.xy, p - i) + g.z;
}

float noise(vec2 p) {
    vec2 i = floor(p);
    vec2 f = p - i;
    float u = fade(f.x), v = fade(f.y);
    float bottom = mix(corner(i, p), corner(i + vec2(1.0, 0.0), p), u);
    float top = mix(corner(i + vec2(0.0, 1.0), p), corner(i + vec2(1.0, 1.0), p), u);
    return mix(bottom, top, v);
}

float turbulence(vec2 p, float pixel) {
    float t = 0.0, scale = 1.0;
    for (int k = 0; k < 12; k++) {
        if (scale <= pixel) break;
        t += abs(noise(p / scale) * scale);
        scale /= 2.0;
    }
    return t;
}

void mainImage(out vec4 fragColor, in vec2 fragCoord) {
    // die Mitte des Fensters ist (0, 0); von unten nach oben geht es von -3 bis 3
    vec2 v = (fragCoord - 0.5 * iResolution.xy) / iResolution.y * 6.0;
    float pixel = 6.0 / iResolution.y;
    float radius = length(v);
    // Perlins moving_corona: die Turbulenz wandert mit der Zeit nach außen
    float dr = turbulence(v - iTime * 0.3 * normalize(v), pixel);
    fragColor = vec4(coronaColor((radius - 1.0 + dr) / 1.8), 1.0);
}
