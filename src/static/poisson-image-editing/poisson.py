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
OMEGA = 1.0          # für die Überrelaxation


# Ab hier schreibst du.


def neighbors(x, y, width, height):
    pass


def sweep(f, mask, b):
    pass


def solve(f, mask, b):
    pass


def fill(picture, mask):
    pass


def laplacian(g, x, y):
    pass


def clone(dest, src, mask):
    pass


def mixed_guidance(fs, g, x, y):
    pass


def clone_mixed(dest, src, mask):
    pass


def decolor(picture, mask):
    pass


def tileable(picture):
    pass
