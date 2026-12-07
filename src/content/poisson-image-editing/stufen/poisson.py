# Poisson Image Editing: alle Funktionen fertig, nach Patrick Pérez, Michel
# Gangnet und Andrew Blake, »Poisson Image Editing« (SIGGRAPH 2003).
# Eine Farbe ist eine Liste [r, g, b] mit Werten von 0 bis 255, ein Bild eine
# Liste von Zeilen, jede Zeile eine Liste von Farben: bild[y][x] ist das Pixel
# in Zeile y und Spalte x. Gerechnet wird mit einem Kanal nach dem anderen:
# ein Kanal ist eine Liste von Zeilen mit Kommazahlen, eine Maske (Omega im
# Paper) eine Liste von Zeilen mit True und False.


# Gegeben: ein Kanal aus einem Bild, drei Kanäle zurück zu einem Bild
# (gerundet, auf 0 bis 255 begrenzt), ein Kanal voller gleicher Zahlen.
def channel(picture, c):
    return [[float(color[c]) for color in row] for row in picture]


def combine(red, green, blue):
    def byte(v):
        return max(0, min(255, int(v + 0.5)))
    return [[[byte(red[y][x]), byte(green[y][x]), byte(blue[y][x])] for x in range(len(red[0]))]
            for y in range(len(red))]


def grid(width, height, value):
    return [[value for _ in range(width)] for _ in range(height)]


# Gegeben: Masken, ein Rechteck von left bis right und von top bis bottom
# (jeweils mit dem Rand) und eine Ellipse um (cx, cy) mit den Radien rx und ry.
def box(width, height, left, top, right, bottom):
    return [[left <= x <= right and top <= y <= bottom for x in range(width)] for y in range(height)]


def ellipse(width, height, cx, cy, rx, ry):
    return [[((x - cx) / rx) ** 2 + ((y - cy) / ry) ** 2 <= 1 for x in range(width)] for y in range(height)]


# Gegeben: ein Bild in Graustufen, mit der Helligkeit jeder Farbe.
def grey(picture):
    def light(c):
        v = int(0.299 * c[0] + 0.587 * c[1] + 0.114 * c[2] + 0.5)
        return [v, v, v]
    return [[light(c) for c in row] for row in picture]


LIMIT = 0.01         # aufhören, wenn sich kein Pixel mehr um so viel ändert
MAX_SWEEPS = 5000    # aber spätestens nach so vielen Durchgängen
OMEGA = 1.9          # für die Überrelaxation


# Ab hier schreibst du.

def neighbors(x, y, width, height):
    result = []
    for qx, qy in ((x - 1, y), (x + 1, y), (x, y - 1), (x, y + 1)):
        if 0 <= qx < width and 0 <= qy < height:
            result.append([qx, qy])
    return result


def sweep(f, mask, b, omega=1.0):
    height, width = len(f), len(f[0])
    largest = 0.0
    for y in range(height):
        for x in range(width):
            if not mask[y][x]:
                continue
            n = neighbors(x, y, width, height)
            total = b[y][x]
            for qx, qy in n:
                total += f[qy][qx]
            new = f[y][x] + omega * (total / len(n) - f[y][x])
            largest = max(largest, abs(new - f[y][x]))
            f[y][x] = new
    return largest


def solve(f, mask, b, omega=1.0):
    count = 0
    while count < MAX_SWEEPS:
        count += 1
        if sweep(f, mask, b, omega) < LIMIT:
            break
    return count


def fill(picture, mask):
    zero = grid(len(picture[0]), len(picture), 0.0)
    channels = []
    for c in range(3):
        f = channel(picture, c)
        solve(f, mask, zero, OMEGA)
        channels.append(f)
    return combine(channels[0], channels[1], channels[2])


def laplacian(g, x, y):
    n = neighbors(x, y, len(g[0]), len(g))
    total = len(n) * g[y][x]
    for qx, qy in n:
        total -= g[qy][qx]
    return total


def clone(dest, src, mask):
    channels = []
    for c in range(3):
        f, g = channel(dest, c), channel(src, c)
        b = [[laplacian(g, x, y) if mask[y][x] else 0.0 for x in range(len(g[0]))] for y in range(len(g))]
        solve(f, mask, b, OMEGA)
        channels.append(f)
    return combine(channels[0], channels[1], channels[2])


def mixed_guidance(fs, g, x, y):
    total = 0.0
    for qx, qy in neighbors(x, y, len(g[0]), len(g)):
        d = fs[y][x] - fs[qy][qx]
        s = g[y][x] - g[qy][qx]
        total += d if abs(d) > abs(s) else s
    return total


def clone_mixed(dest, src, mask):
    channels = []
    for c in range(3):
        f, g = channel(dest, c), channel(src, c)
        b = [[mixed_guidance(f, g, x, y) if mask[y][x] else 0.0 for x in range(len(g[0]))] for y in range(len(g))]
        solve(f, mask, b, OMEGA)
        channels.append(f)
    return combine(channels[0], channels[1], channels[2])


def decolor(picture, mask):
    return clone(grey(picture), picture, mask)


def tileable(picture):
    height, width = len(picture), len(picture[0])
    mask = box(width, height, 1, 1, width - 2, height - 2)
    channels = []
    for c in range(3):
        g = channel(picture, c)
        f = channel(picture, c)
        for x in range(width):
            f[0][x] = f[height - 1][x] = (g[0][x] + g[height - 1][x]) / 2
        for y in range(height):
            f[y][0] = f[y][width - 1] = (g[y][0] + g[y][width - 1]) / 2
        corner = (g[0][0] + g[0][width - 1] + g[height - 1][0] + g[height - 1][width - 1]) / 4
        f[0][0] = f[0][width - 1] = f[height - 1][0] = f[height - 1][width - 1] = corner
        b = [[laplacian(g, x, y) if mask[y][x] else 0.0 for x in range(width)] for y in range(height)]
        solve(f, mask, b, OMEGA)
        channels.append([row[:width - 1] for row in f[:height - 1]])
    return combine(channels[0], channels[1], channels[2])
