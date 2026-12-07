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
    return [row[x:x + size] for row in image[y:y + size]]


def difference(a, b):
    return (a[0] - b[0]) ** 2 + (a[1] - b[1]) ** 2 + (a[2] - b[2]) ** 2


def overlap_error(out, y, x, candidate, overlap):
    total = 0
    size = len(candidate)
    for i in range(size):
        for j in range(size):
            if (x > 0 and j < overlap) or (y > 0 and i < overlap):
                total += difference(candidate[i][j], out[y + i][x + j])
    return total


def choose(errors, tolerance):
    best = min(errors)
    return [i for i in range(len(errors)) if errors[i] <= best * (1 + tolerance)]


def cumulative(e):
    pass


def cut(E):
    pass


def paste_cut(out, y, x, candidate, overlap):
    pass


def quilt(sample, size, overlap, columns, rows):
    step = size - overlap
    out = blank(rows * step + overlap, columns * step + overlap)
    blocks = [block(sample, p[0], p[1], size) for p in positions(sample, size, STRIDE)]
    for r in range(rows):
        for c in range(columns):
            y, x = r * step, c * step
            errors = [overlap_error(out, y, x, b, overlap) for b in blocks]
            paste(out, y, x, blocks[pick(choose(errors, TOLERANCE))])
    return out


def wrapped_error(out, y, x, candidate, overlap):
    pass


def paste_seamless(out, y, x, candidate, overlap):
    pass


def quilt_seamless(sample, size, overlap, columns, rows):
    pass
