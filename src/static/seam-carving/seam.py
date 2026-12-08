# Seam Carving: alle Funktionen fertig, nach Shai Avidan und Ariel Shamir,
# »Seam Carving for Content-Aware Image Resizing« (SIGGRAPH 2007).
# Eine Farbe ist eine Liste [r, g, b] mit Werten von 0 bis 255, ein Bild eine
# Liste von Zeilen, jede Zeile eine Liste von Farben: bild[y][x] ist das Pixel
# in Zeile y und Spalte x. Eine Naht ist eine Liste mit einer Spalte für jede
# Zeile, von oben nach unten.


# Gegeben: wie verschieden zwei Farben sind, die Unterschiede der drei Kanäle
# als Beträge zusammengezählt.
def difference(a, b):
    return abs(a[0] - b[0]) + abs(a[1] - b[1]) + abs(a[2] - b[2])


# Gegeben: eine Maske, True in einem Rechteck von left bis right und von top bis
# bottom (jeweils mit dem Rand), sonst False.
def box(width, height, left, top, right, bottom):
    return [[left <= x <= right and top <= y <= bottom for x in range(width)] for y in range(height)]


REMOVE = -1000000    # die Energie der Pixel, die verschwinden sollen


# Ab hier schreibst du.


def energy(picture):
    pass


def remove_columns(picture, k):
    pass


def remove_pixels(picture, k):
    pass


def cumulative(e):
    pass


def seam(M):
    pass


def remove_seam(grid, path):
    pass


def carve(picture, k):
    pass


def transpose(grid):
    pass


def carve_height(picture, k):
    pass


def remove_object(picture, mask):
    pass


def first_seams(picture, k):
    pass


def widen(picture, k):
    pass


def index_map(picture, k):
    pass


def resize(picture, V, width):
    pass


def costs(picture, y, x):
    pass


def cumulative_forward(picture):
    pass


def seam_forward(picture, M):
    pass


def carve_forward(picture, k):
    pass
