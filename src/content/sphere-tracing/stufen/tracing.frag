// Sphere Tracing auf dem Grafikchip: für jedes Pixel ein Strahl, so wie in
// deinem Programm. tracing.html zeigt diesen Shader. Die Kugel wandert mit
// der Zeit in den Torus hinein und wieder heraus; mit der Maus drehst du
// den Blick um die Szene.

const float EPSILON = 0.001;
const float FAR = 30.0;
const vec3 LIGHT = vec3(-0.6, 1.0, -0.5) / 1.2689;   // Länge 1

// Ab hier schreibst du.

float sphere(vec3 p, vec3 center, float radius) {
    return length(p - center) - radius;
}

float plane(vec3 p, float height) {
    return p.y - height;
}

float torus(vec3 p, vec3 center, float big, float small) {
    vec3 q = p - center;
    return length(vec2(length(q.xz) - big, q.y)) - small;
}

float blend(float fa, float fb, float ra, float rb, float p) {
    float ga = max(1.0 - fa / ra, 0.0), gb = max(1.0 - fb / rb, 0.0);
    if (ga + gb == 0.0) return min(fa, fb);
    return (ga * ra + gb * rb) / (ga + gb) * (1.0 - pow(pow(ga, p) + pow(gb, p), 1.0 / p));
}

// der Boden und die Kugel, die mit der Zeit in den Torus wandert
float scene(vec3 p) {
    vec3 center = vec3(-0.2 - 1.2 * (0.5 + 0.5 * cos(iTime * 0.7)), 1.0, 1.0);
    float melted = blend(sphere(p, center, 1.0), torus(p, vec3(1.1, 0.3, 0.6), 0.8, 0.3), 0.6, 0.6, 2.0);
    return min(plane(p, 0.0), melted / sqrt(2.0));
}

// Figure 1: das t der ersten Fläche, oder -1.0, wenn der Strahl keine trifft
float trace(vec3 origin, vec3 direction) {
    float t = 0.0;
    for (int i = 0; i < 300; i++) {
        if (t >= FAR) break;
        float d = scene(origin + direction * t);
        if (d < EPSILON) return t;
        t += d;
    }
    return -1.0;
}

vec3 normal(vec3 p) {
    float h = 0.0001;
    return normalize(vec3(
        scene(p + vec3(h, 0.0, 0.0)) - scene(p - vec3(h, 0.0, 0.0)),
        scene(p + vec3(0.0, h, 0.0)) - scene(p - vec3(0.0, h, 0.0)),
        scene(p + vec3(0.0, 0.0, h)) - scene(p - vec3(0.0, 0.0, h))));
}

float light(vec3 p, vec3 n) {
    if (trace(p + n * 0.01, LIGHT) >= 0.0) return 0.2;
    return max(0.2, dot(n, LIGHT));
}

void mainImage(out vec4 fragColor, in vec2 fragCoord) {
    // das Auge kreist mit der Maus um die Mitte der Szene
    float angle = iMouse.x > 0.0 ? (iMouse.x / iResolution.x - 0.5) * 3.0 : 0.0;
    vec3 eye = vec3(4.0 * sin(angle), 1.6, 1.0 - 5.0 * cos(angle));
    vec3 forward = normalize(vec3(0.0, 0.6, 1.0) - eye);
    vec3 right = normalize(cross(vec3(0.0, 1.0, 0.0), forward));
    vec3 up = cross(forward, right);
    vec2 uv = (2.0 * fragCoord - iResolution.xy) / iResolution.y;
    vec3 direction = normalize(forward * 1.6 + right * uv.x + up * uv.y);
    float t = trace(eye, direction);
    vec3 colour = vec3(0.67, 0.77, 0.87);
    if (t >= 0.0) {
        vec3 p = eye + direction * t;
        colour = light(p, normal(p)) * vec3(1.0, 0.96, 0.9);
    }
    fragColor = vec4(colour, 1.0);
}
