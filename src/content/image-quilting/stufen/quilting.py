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
    E = [list(e[0])]
    for i in range(1, len(e)):
        above = E[i - 1]
        row = []
        for j in range(len(e[i])):
            row.append(e[i][j] + min(above[max(0, j - 1):j + 2]))
        E.append(row)
    return E


def cut(E):
    last = E[-1]
    j = last.index(min(last))
    path = [j]
    for i in range(len(E) - 2, -1, -1):
        lo = max(0, j - 1)
        row = E[i][lo:j + 2]
        j = lo + row.index(min(row))
        path.append(j)
    path.reverse()
    return path


def paste_cut(out, y, x, candidate, overlap):
    size = len(candidate)
    keep = [[True] * size for _ in range(size)]
    if x > 0:
        e = [[difference(candidate[i][j], out[y + i][x + j]) for j in range(overlap)] for i in range(size)]
        path = cut(cumulative(e))
        for i in range(size):
            for j in range(path[i]):
                keep[i][j] = False
    if y > 0:
        e = [[difference(candidate[i][j], out[y + i][x + j]) for i in range(overlap)] for j in range(size)]
        path = cut(cumulative(e))
        for j in range(size):
            for i in range(path[j]):
                keep[i][j] = False
    for i in range(size):
        for j in range(size):
            if keep[i][j]:
                out[y + i][x + j] = candidate[i][j]


def quilt(sample, size, overlap, columns, rows):
    step = size - overlap
    out = blank(rows * step + overlap, columns * step + overlap)
    blocks = [block(sample, p[0], p[1], size) for p in positions(sample, size, STRIDE)]
    for r in range(rows):
        for c in range(columns):
            y, x = r * step, c * step
            errors = [overlap_error(out, y, x, b, overlap) for b in blocks]
            paste_cut(out, y, x, blocks[pick(choose(errors, TOLERANCE))], overlap)
    return out


def wrapped_error(out, y, x, candidate, overlap):
    height, width = len(out), len(out[0])
    size = len(candidate)
    right = x + size > width
    bottom = y + size > height
    total = 0
    for i in range(size):
        for j in range(size):
            if ((x > 0 and j < overlap) or (y > 0 and i < overlap)
                    or (right and j >= size - overlap) or (bottom and i >= size - overlap)):
                total += difference(candidate[i][j], out[(y + i) % height][(x + j) % width])
    return total


def paste_seamless(out, y, x, candidate, overlap):
    height, width = len(out), len(out[0])
    size = len(candidate)
    keep = [[True] * size for _ in range(size)]

    def old(i, j):
        return out[(y + i) % height][(x + j) % width]
    if x > 0:
        path = cut(cumulative([[difference(candidate[i][j], old(i, j)) for j in range(overlap)] for i in range(size)]))
        for i in range(size):
            for j in range(path[i]):
                keep[i][j] = False
    if x + size > width:
        first = size - overlap
        path = cut(cumulative([[difference(candidate[i][j], old(i, j)) for j in range(first, size)] for i in range(size)]))
        for i in range(size):
            for j in range(first + path[i] + 1, size):
                keep[i][j] = False
    if y > 0:
        path = cut(cumulative([[difference(candidate[i][j], old(i, j)) for i in range(overlap)] for j in range(size)]))
        for j in range(size):
            for i in range(path[j]):
                keep[i][j] = False
    if y + size > height:
        first = size - overlap
        path = cut(cumulative([[difference(candidate[i][j], old(i, j)) for i in range(first, size)] for j in range(size)]))
        for j in range(size):
            for i in range(first + path[j] + 1, size):
                keep[i][j] = False
    for i in range(size):
        for j in range(size):
            if keep[i][j]:
                out[(y + i) % height][(x + j) % width] = candidate[i][j]


def quilt_seamless(sample, size, overlap, columns, rows):
    step = size - overlap
    out = blank(rows * step, columns * step)
    blocks = [block(sample, p[0], p[1], size) for p in positions(sample, size, STRIDE)]
    for r in range(rows):
        for c in range(columns):
            y, x = r * step, c * step
            errors = [wrapped_error(out, y, x, b, overlap) for b in blocks]
            paste_seamless(out, y, x, blocks[pick(choose(errors, TOLERANCE))], overlap)
    return out
