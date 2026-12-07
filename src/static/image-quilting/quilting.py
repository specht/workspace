# Image Quilting: alle Funktionen fertig, nach Alexei A. Efros und William T.
# Freeman, »Image Quilting for Texture Synthesis and Transfer« (SIGGRAPH 2001).
# Eine Farbe ist eine Liste [r, g, b] mit Werten von 0 bis 255, ein Bild eine
# Liste von Zeilen, jede Zeile eine Liste von Farben: bild[y][x] ist das Pixel
# in Zeile y und Spalte x.


# Gegeben: ein Zufall, der in jeder Sprache dieselben Zahlen liefert.
_state = 1


def seed(n):
    global _state
    _state = n % 2147483647 or 1


def pick(items):
    global _state
    _state = _state * 48271 % 2147483647
    return items[_state % len(items)]


# Gegeben: ein schwarzes Bild, ein Block ins Bild kopiert, die Ecken der
# Blöcke im Beispiel, die infrage kommen (alle STRIDE Pixel einer).
def blank(height, width):
    return [[[0, 0, 0] for _ in range(width)] for _ in range(height)]


def paste(out, y, x, candidate):
    for i in range(len(candidate)):
        for j in range(len(candidate)):
            out[y + i][x + j] = candidate[i][j]


def positions(sample, size, stride):
    return [[y, x] for y in range(0, len(sample) - size + 1, stride)
            for x in range(0, len(sample[0]) - size + 1, stride)]


TOLERANCE = 0.1
STRIDE = 2


# Ab hier schreibst du.


def block(image, y, x, size):
    pass


def difference(a, b):
    pass


def overlap_error(out, y, x, candidate, overlap):
    pass


def choose(errors, tolerance):
    pass


def cumulative(e):
    pass


def cut(E):
    pass


def paste_cut(out, y, x, candidate, overlap):
    pass


def quilt(sample, size, overlap, columns, rows):
    pass


def wrapped_error(out, y, x, candidate, overlap):
    pass


def paste_seamless(out, y, x, candidate, overlap):
    pass


def quilt_seamless(sample, size, overlap, columns, rows):
    pass
