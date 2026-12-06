// Der Morph auf dem Grafikchip: für jedes Pixel dieselbe Rechnung wie in
// deinem Programm. morph.html zeigt diesen Shader. Bis du die Funktionen
// geschrieben hast, verbiegt warpPoint nichts, und die Gesichter werden nur
// überblendet.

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
    return vec2(0.0);
}

vec2 sourcePoint(vec2 c, vec2 p2, vec2 q2) {
    return vec2(0.0);
}

float distanceToLine(vec2 x, vec2 p, vec2 q) {
    return 0.0;
}

// wohin im Quellbild gehört x, wenn die Linien bei t stehen und src die Linien des Quellbilds sind?
vec2 warpPoint(vec2 x, float t, vec4 src[57]) {
    return x;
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
