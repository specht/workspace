// Der Morph auf dem Grafikchip: für jedes Pixel dieselbe Rechnung wie in
// deinem Programm, sechzigmal in der Sekunde. morph.html zeigt diesen Shader.

uniform sampler2D faceA;
uniform sampler2D faceB;
uniform vec4 linesA[57];   // jede Linie: P.x, P.y, Q.x, Q.y in Pixeln, y nach unten
uniform vec4 linesB[57];

const float A = 1.0, B = 2.0, P = 0.5;

vec2 perpendicular(vec2 v) {
    return vec2(-v.y, v.x);
}

// Ab hier schreibst du.

vec2 uv(vec2 x, vec2 p, vec2 q) {
    vec2 d = q - p;
    return vec2(dot(x - p, d) / dot(d, d), dot(x - p, perpendicular(d)) / length(d));
}

vec2 sourcePoint(vec2 c, vec2 p2, vec2 q2) {
    vec2 d = q2 - p2;
    return p2 + c.x * d + c.y * perpendicular(d) / length(d);
}

float distanceToLine(vec2 x, vec2 p, vec2 q) {
    vec2 c = uv(x, p, q);
    if (c.x < 0.0) return length(x - p);
    if (c.x > 1.0) return length(x - q);
    return abs(c.y);
}

// wohin im Quellbild gehört x, wenn die Linien bei t stehen und src die Linien des Quellbilds sind?
vec2 warpPoint(vec2 x, float t, vec4 src[57]) {
    vec2 dsum = vec2(0.0);
    float weightsum = 0.0;
    for (int i = 0; i < 57; i++) {
        vec4 dst = mix(linesA[i], linesB[i], t);
        vec2 xs = sourcePoint(uv(x, dst.xy, dst.zw), src[i].xy, src[i].zw);
        float w = pow(pow(length(dst.zw - dst.xy), P) / (A + distanceToLine(x, dst.xy, dst.zw)), B);
        dsum += (xs - x) * w;
        weightsum += w;
    }
    return x + dsum / weightsum;
}

void mainImage(out vec4 fragColor, in vec2 fragCoord) {
    // das Bild als Quadrat in der Mitte, 256 Pixel des Bildes, y nach unten
    float side = min(iResolution.x, iResolution.y);
    vec2 x = (fragCoord - 0.5 * (iResolution.xy - vec2(side))) / side * 256.0;
    x.y = 256.0 - x.y;
    if (x.x < 0.0 || x.y < 0.0 || x.x > 256.0 || x.y > 256.0) {
        fragColor = vec4(0.06, 0.08, 0.12, 1.0);
        return;
    }
    float t = 0.5 - 0.5 * cos(iTime * 0.8);
    vec4 a = texture(faceA, warpPoint(x, t, linesA) / 256.0);
    vec4 b = texture(faceB, warpPoint(x, t, linesB) / 256.0);
    fragColor = mix(a, b, t);
}
