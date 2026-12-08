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
    height, width = len(picture), len(picture[0])
    e = []
    for y in range(height):
        row = []
        for x in range(width):
            p = picture[y][x]
            total = 0
            if width > 1:
                total += difference(p, picture[y][x + 1] if x + 1 < width else picture[y][x - 1])
            if height > 1:
                total += difference(p, picture[y + 1][x] if y + 1 < height else picture[y - 1][x])
            row.append(total)
        e.append(row)
    return e


def remove_columns(picture, k):
    e = energy(picture)
    width = len(e[0])
    sums = [sum(row[x] for row in e) for x in range(width)]
    gone = set(sorted(range(width), key=lambda x: (sums[x], x))[:k])
    return [[row[x] for x in range(width) if x not in gone] for row in picture]


def remove_pixels(picture, k):
    e = energy(picture)
    result = []
    for y, row in enumerate(picture):
        gone = set(sorted(range(len(row)), key=lambda x: (e[y][x], x))[:k])
        result.append([row[x] for x in range(len(row)) if x not in gone])
    return result


def cumulative(e):
    M = [list(e[0])]
    for y in range(1, len(e)):
        above = M[y - 1]
        M.append([e[y][x] + min(above[max(0, x - 1):x + 2]) for x in range(len(e[y]))])
    return M


def seam(M):
    last = M[-1]
    x = last.index(min(last))
    path = [x]
    for y in range(len(M) - 2, -1, -1):
        lo = max(0, x - 1)
        row = M[y][lo:x + 2]
        x = lo + row.index(min(row))
        path.append(x)
    path.reverse()
    return path


def remove_seam(grid, path):
    return [row[:path[y]] + row[path[y] + 1:] for y, row in enumerate(grid)]


def carve(picture, k):
    for _ in range(k):
        picture = remove_seam(picture, seam(cumulative(energy(picture))))
    return picture


def transpose(grid):
    return [[grid[y][x] for y in range(len(grid))] for x in range(len(grid[0]))]


def carve_height(picture, k):
    return transpose(carve(transpose(picture), k))


def remove_object(picture, mask):
    while any(any(row) for row in mask):
        e = energy(picture)
        for y in range(len(e)):
            for x in range(len(e[0])):
                if mask[y][x]:
                    e[y][x] = REMOVE
        path = seam(cumulative(e))
        picture = remove_seam(picture, path)
        mask = remove_seam(mask, path)
    return picture


def first_seams(picture, k):
    places = [list(range(len(row))) for row in picture]
    seams = []
    for _ in range(k):
        path = seam(cumulative(energy(picture)))
        seams.append([places[y][x] for y, x in enumerate(path)])
        picture = remove_seam(picture, path)
        places = remove_seam(places, path)
    return seams


def widen(picture, k):
    width = len(picture[0])
    doubled = [set() for _ in picture]
    for path in first_seams(picture, k):
        for y, x in enumerate(path):
            doubled[y].add(x)
    result = []
    for y, row in enumerate(picture):
        new = []
        for x in range(width):
            new.append(row[x])
            if x in doubled[y]:
                right = row[x + 1] if x + 1 < width else row[x]
                new.append([(row[x][c] + right[c]) // 2 for c in range(3)])
        result.append(new)
    return result


def index_map(picture, k):
    V = [[k] * len(row) for row in picture]
    for t, path in enumerate(first_seams(picture, k)):
        for y, x in enumerate(path):
            V[y][x] = t
    return V


def resize(picture, V, width):
    limit = len(picture[0]) - width
    return [[picture[y][x] for x in range(len(row)) if V[y][x] >= limit] for y, row in enumerate(picture)]


def costs(picture, y, x):
    height, width = len(picture), len(picture[0])

    def at(qy, qx):
        if 0 <= qy < height and 0 <= qx < width:
            return picture[qy][qx]
        return picture[y][x]
    left, right, above = at(y, x - 1), at(y, x + 1), at(y - 1, x)
    up = difference(right, left)
    return [up + difference(above, left), up, up + difference(above, right)]


def cumulative_forward(picture):
    height, width = len(picture), len(picture[0])
    M = [[costs(picture, 0, x)[1] for x in range(width)]]
    for y in range(1, height):
        row = []
        for x in range(width):
            c = costs(picture, y, x)
            options = [M[y - 1][x] + c[1]]
            if x > 0:
                options.append(M[y - 1][x - 1] + c[0])
            if x + 1 < width:
                options.append(M[y - 1][x + 1] + c[2])
            row.append(min(options))
        M.append(row)
    return M


def seam_forward(picture, M):
    width = len(M[0])
    last = M[-1]
    x = last.index(min(last))
    path = [x]
    for y in range(len(M) - 1, 0, -1):
        c = costs(picture, y, x)
        best, step = None, 0
        for dx in (-1, 0, 1):
            if 0 <= x + dx < width:
                v = M[y - 1][x + dx] + c[dx + 1]
                if best is None or v < best:
                    best, step = v, dx
        x += step
        path.append(x)
    path.reverse()
    return path


def carve_forward(picture, k):
    for _ in range(k):
        picture = remove_seam(picture, seam_forward(picture, cumulative_forward(picture)))
    return picture
