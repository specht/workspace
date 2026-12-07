# Sphere Tracing: alle Funktionen fertig, nach John C. Hart, »Sphere Tracing:
# A Geometric Method for the Antialiased Ray Tracing of Implicit Surfaces«
# (The Visual Computer, 1996). Ein Punkt und eine Richtung sind Listen
# [x, y, z]: x nach rechts, y nach oben, z vom Auge weg in die Szene.
import math


# Gegeben: Rechnen mit Vektoren
def add(a, b):
    return [a[0] + b[0], a[1] + b[1], a[2] + b[2]]


def sub(a, b):
    return [a[0] - b[0], a[1] - b[1], a[2] - b[2]]


def scale(v, s):
    return [v[0] * s, v[1] * s, v[2] * s]


def dot(a, b):
    return a[0] * b[0] + a[1] * b[1] + a[2] * b[2]


def length(v):
    return math.sqrt(dot(v, v))


def normalize(v):
    return scale(v, 1 / length(v))


# Gegeben: Noise im Raum wie bei Perlin, mit Werten ungefähr von -1 bis 1.
# In 200.000 Stichproben änderte es sich nie schneller als um 2,3 je
# Längeneinheit; als Lipschitz-Schranke nehmen wir 2,5.
_PERM = [183, 129, 97, 201, 121, 73, 127, 1, 110, 194, 112, 218, 54, 103, 154, 187,
         8, 10, 227, 228, 5, 31, 0, 78, 231, 147, 115, 221, 93, 62, 253, 142,
         220, 204, 6, 28, 116, 185, 222, 124, 224, 123, 162, 216, 252, 212, 24, 48,
         139, 146, 210, 17, 166, 132, 195, 99, 23, 248, 159, 125, 135, 173, 234, 63,
         40, 134, 41, 51, 209, 88, 241, 199, 16, 102, 160, 26, 82, 246, 109, 118,
         92, 18, 217, 219, 14, 206, 45, 85, 225, 186, 133, 155, 71, 161, 52, 182,
         44, 61, 192, 65, 144, 174, 237, 158, 171, 22, 138, 42, 69, 32, 126, 149,
         164, 145, 244, 105, 9, 100, 235, 178, 168, 79, 119, 34, 46, 95, 19, 98,
         207, 111, 240, 27, 59, 39, 50, 58, 238, 74, 141, 20, 247, 254, 120, 47,
         89, 255, 211, 233, 113, 35, 108, 131, 68, 29, 137, 165, 176, 223, 55, 188,
         189, 198, 86, 179, 172, 196, 90, 163, 122, 169, 83, 37, 175, 13, 170, 33,
         70, 229, 208, 130, 203, 190, 60, 181, 243, 76, 53, 36, 213, 200, 38, 239,
         57, 226, 180, 191, 117, 153, 21, 114, 151, 148, 30, 156, 242, 80, 205, 202,
         101, 7, 75, 49, 91, 106, 249, 214, 25, 157, 250, 140, 11, 230, 128, 64,
         81, 197, 66, 84, 43, 2, 104, 4, 150, 87, 152, 3, 15, 251, 245, 94,
         177, 72, 67, 167, 12, 96, 236, 136, 56, 215, 77, 184, 143, 107, 193, 232]
_GRAD = [[1, 1, 0], [-1, 1, 0], [1, -1, 0], [-1, -1, 0], [1, 0, 1], [-1, 0, 1],
         [1, 0, -1], [-1, 0, -1], [0, 1, 1], [0, -1, 1], [0, 1, -1], [0, -1, -1]]
NOISE_LIPSCHITZ = 2.5


def _fade(t):
    return t * t * (3 - 2 * t)


def _corner(ix, iy, iz, x, y, z):
    g = _GRAD[_PERM[(_PERM[(_PERM[ix & 255] + iy) & 255] + iz) & 255] % 12]
    return g[0] * (x - ix) + g[1] * (y - iy) + g[2] * (z - iz)


def noise(p):
    x, y, z = p
    ix, iy, iz = math.floor(x), math.floor(y), math.floor(z)
    u, v, w = _fade(x - ix), _fade(y - iy), _fade(z - iz)
    def lerp(a, b, t):
        return a + (b - a) * t
    c = [[[_corner(ix + i, iy + j, iz + k, x, y, z) for k in (0, 1)] for j in (0, 1)] for i in (0, 1)]
    return lerp(lerp(lerp(c[0][0][0], c[1][0][0], u), lerp(c[0][1][0], c[1][1][0], u), v),
                lerp(lerp(c[0][0][1], c[1][0][1], u), lerp(c[0][1][1], c[1][1][1], u), v), w)


# Gegeben: ein Würfel um center mit der halben Kantenlänge half, mit der
# »chessboard metric« aus Anhang B: der größte der drei Abstände
def box(p, center, half):
    q = sub(p, center)
    return max(abs(q[0]), abs(q[1]), abs(q[2])) - half


# Ab hier schreibst du.

# Anhang A, Gleichung (24), verschoben: der Abstand zur Kugel um center
def sphere(p, center, radius):
    return length(sub(p, center)) - radius


# Anhang A, Gleichung (23): der Abstand zum Boden, der Ebene y = height
def plane(p, height):
    return p[1] - height


# Anhang A, Gleichung (27): ein Torus um die y-Achse durch center, flach
# liegend, mit großem Radius big und kleinem Radius small
def torus(p, center, big, small):
    q = sub(p, center)
    ring = math.hypot(q[0], q[2]) - big
    return math.hypot(ring, q[1]) - small


# Abschnitt 2.5: Vereinigung, Schnitt und Differenz
def union(a, b):
    return min(a, b)


def intersection(a, b):
    return max(a, b)


def difference(a, b):
    return max(a, -b)


# die Szene: ein Boden, eine Kugel und ein Torus
def scene(p):
    return union(plane(p, 0), union(sphere(p, [-1, 1, 1], 1), torus(p, [1.4, 0.3, 0.6], 0.8, 0.3)))


# eine Kugel, aus der ein Würfel geschnitten ist
def carved(p):
    return union(plane(p, 0), difference(sphere(p, [0, 1, 1], 1), box(p, [0.6, 1.5, 0.4], 0.6)))


EPSILON = 0.001
FAR = 30


# Figure 1: der Strahl von origin in Richtung direction (Länge 1); das t der
# ersten Fläche, oder None, wenn er keine trifft
def trace(origin, direction, distance=scene):
    t = 0
    while t < FAR:
        d = distance(add(origin, scale(direction, t)))
        if d < EPSILON:
            return t
        t += d
    return None


# wie trace, aber die Zahl der Schritte bis zur Fläche oder bis FAR (das
# »work image« aus Figure 8)
def steps(origin, direction, distance=scene):
    t, n = 0, 0
    while t < FAR:
        n += 1
        d = distance(add(origin, scale(direction, t)))
        if d < EPSILON:
            return n
        t += d
    return n


# Abschnitt 4.1: die Normale aus sechs Werten der Abstandsfunktion
def normal(p, distance=scene):
    h = 0.0001
    return normalize([distance([p[0] + h, p[1], p[2]]) - distance([p[0] - h, p[1], p[2]]),
                      distance([p[0], p[1] + h, p[2]]) - distance([p[0], p[1] - h, p[2]]),
                      distance([p[0], p[1], p[2] + h]) - distance([p[0], p[1], p[2] - h])])


LIGHT = normalize([-0.6, 1, -0.5])


# die Helligkeit an einem Punkt p der Fläche mit der Normalen n: Lambert,
# nie unter 0.2, und 0.2, wo ein Strahl zum Licht vorher eine Fläche trifft
def light(p, n, distance=scene):
    if trace(add(p, scale(n, 0.01)), LIGHT, distance) is not None:
        return 0.2
    return max(0.2, dot(n, LIGHT))


# Anhang D.2, Gleichungen (42) und (43): die Kugel und der Torus,
# verschmolzen mit dem superelliptischen Blend
def blend(fa, fb, ra, rb, p):
    ga, gb = max(1 - fa / ra, 0), max(1 - fb / rb, 0)
    if ga + gb == 0:
        return min(fa, fb)
    return (ga * ra + gb * rb) / (ga + gb) * (1 - (ga ** p + gb ** p) ** (1 / p))


# Der Blend ist keine Schranke: Er kann bis zu √2-mal so steil sein wie die
# beiden Abstände (wenn sie in dieselbe Richtung steigen). Satz 1: geteilt
# durch √2 ist er eine.
def blended(p):
    melted = blend(sphere(p, [-0.2, 1, 1], 1), torus(p, [1.1, 0.3, 0.6], 0.8, 0.3), 0.6, 0.6, 2)
    return union(plane(p, 0), melted / math.sqrt(2))


# Anhang F: eine Kugel, verbeult von Noise, geteilt durch die Lipschitz-
# Schranke (Satz 1), damit kein Schritt durch die Fläche springt
def lava(p):
    amount, size = 0.3, 2
    bumpy = sphere(p, [0, 1, 1], 1) + amount * noise(scale(p, size))
    return union(plane(p, 0), bumpy / (1 + amount * size * NOISE_LIPSCHITZ))


# Üben und knobeln: weiche Schatten nach Inigo Quilez (um 2010, nach dem
# Paper): Wie knapp verfehlt der Strahl zum Licht eine Fläche? 0 im vollen
# Schatten, 1 im vollen Licht, dazwischen der Halbschatten
def soft_shadow(p, k, distance=scene):
    result, t = 1.0, 0.02
    while t < FAR:
        h = distance(add(p, scale(LIGHT, t)))
        if h < EPSILON:
            return 0.0
        result = min(result, k * h / t)
        t += h
    return result
