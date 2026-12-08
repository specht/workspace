#!/usr/bin/env python3
"""Drawings of »Seam Carving«:

- kumuliert.svg: the energy e of a small picture (5 rows, 6 columns), the
  cumulative M of Section 3 and the cheapest seam in both
- spalten.svg: why first_seams keeps the original columns: a grid of column
  numbers, the first seam removed, the second seam found in the narrower
  grid and looked up in it
- vorwaerts.svg: forward energy after Rubinstein, Shamir and Avidan (2008),
  Figure 7: the three steps of a seam into the pixel p, the pixels removed,
  and the new neighbours whose difference is the cost

    src/scripts/drawings python3 src/content/seam-carving/bilder/zeichnungen.py

then src/scripts/render-svg.rb for each.
"""
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, '..', '..', '..', '..'))
sys.path.insert(0, os.path.join(REPO, 'src', 'scripts'))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), 'stufen'))
from diagram_labels import math  # noqa: E402
import seam as S  # noqa: E402

OUT = os.path.dirname(HERE)
TEXT, NOTE, BLUE, GREEN, AMBER, LINE, RED = '#1f2937', '#6b7280', '#2b5fb4', '#16a34a', '#d97706', '#d1d5db', '#dc2626'
LIGHT_BLUE, LIGHT_AMBER, LIGHT_GREEN = 'rgb(219,231,250)', 'rgb(253,230,190)', 'rgb(209,240,218)'
HEAD = '<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="0 0 {w} {h}" width="{w}" height="{h}" font-family="IBM Plex Sans, DejaVu Sans, sans-serif">\n'
MONO = '0xProto, DejaVu Sans Mono, monospace'


def save(name, w, h, el):
    open(os.path.join(OUT, name), 'w').write(HEAD.format(w=w, h=h) + '\n'.join(el) + '\n</svg>\n')


def text(x, y, s, size=16, color=TEXT, anchor='start', weight='normal', family=None):
    f = f' font-family="{family}"' if family else ''
    return f'<text x="{x:.1f}" y="{y:.1f}" font-size="{size}" fill="{color}" text-anchor="{anchor}" font-weight="{weight}"{f}>{s}</text>'


def rect(x, y, w, h, fill='none', stroke=TEXT, width=1.5, dash=None, opacity=None):
    d = f' stroke-dasharray="{dash}"' if dash else ''
    o = f' fill-opacity="{opacity}"' if opacity is not None else ''
    return f'<rect x="{x:.1f}" y="{y:.1f}" width="{w:.1f}" height="{h:.1f}" fill="{fill}" stroke="{stroke}" stroke-width="{width}"{d}{o}/>'


def line(p, q, color, width=2, dash=None):
    d = f' stroke-dasharray="{dash}"' if dash else ''
    return f'<line x1="{p[0]:.1f}" y1="{p[1]:.1f}" x2="{q[0]:.1f}" y2="{q[1]:.1f}" stroke="{color}" stroke-width="{width}" stroke-linecap="round"{d}/>'


def arrow(p, q, color, width=2, size=10):
    import math as m
    a = m.atan2(q[1] - p[1], q[0] - p[0])
    l = (q[0] - size * m.cos(a) + size * 0.5 * m.sin(a), q[1] - size * m.sin(a) - size * 0.5 * m.cos(a))
    r = (q[0] - size * m.cos(a) - size * 0.5 * m.sin(a), q[1] - size * m.sin(a) + size * 0.5 * m.cos(a))
    end = (q[0] - size * 0.8 * m.cos(a), q[1] - size * 0.8 * m.sin(a))
    return (f'<line x1="{p[0]:.1f}" y1="{p[1]:.1f}" x2="{end[0]:.1f}" y2="{end[1]:.1f}" stroke="{color}" stroke-width="{width}"/>' +
            f'<polygon points="{q[0]:.1f},{q[1]:.1f} {l[0]:.1f},{l[1]:.1f} {r[0]:.1f},{r[1]:.1f}" fill="{color}"/>')


# --- kumuliert.svg -----------------------------------------------------------
sys.path.insert(0, HERE)
from make_tasks import E  # noqa: E402
M = S.cumulative(E)
path = S.seam(M)
CELL = 34


def table(x0, y0, values, title, sub):
    out = [text(x0 + 3 * CELL, y0 - 30, title, size=18, anchor='middle', weight='600', family=MONO),
           text(x0 + 3 * CELL, y0 - 10, sub, size=15, color=NOTE, anchor='middle')]
    for last in (False, True):
        for i, row in enumerate(values):
            for j, v in enumerate(row):
                on = path[i] == j
                if on != last:
                    continue
                out.append(rect(x0 + j * CELL, y0 + i * CELL, CELL, CELL, fill=LIGHT_GREEN if on else '#ffffff',
                                stroke=GREEN if on else LINE, width=2 if on else 1.2))
                out.append(text(x0 + j * CELL + CELL / 2, y0 + i * CELL + CELL / 2 + 6, v, size=17, anchor='middle',
                                weight='600' if on else 'normal', family=MONO))
    return out


el = []
GX, GY = 20, 60
el += table(GX, GY, E, 'e', 'Energie je Pixel')
MX = GX + 6 * CELL + 70
el += table(MX, GY, M, 'M', 'billigster Weg von oben')
el.append(arrow((GX + 6 * CELL + 12, GY + 2.5 * CELL), (MX - 12, GY + 2.5 * CELL), NOTE, 1.5))
for i in range(1, len(M)):
    el.append(line((MX + path[i - 1] * CELL + CELL / 2, GY + (i - 1) * CELL + CELL / 2 + 11),
                   (MX + path[i] * CELL + CELL / 2, GY + i * CELL + CELL / 2 - 12), GREEN, 2.5))
i, j = 2, path[2]
above = [M[1][k] for k in range(max(0, j - 1), min(6, j + 2))]
FY = GY + 5 * CELL + 34
el.append(text(GX, FY, f'Zeile 2, Spalte {j}: {E[i][j]} + min({", ".join(map(str, above))}) = {M[i][j]}', size=16, family=MONO))
el.append(text(GX, FY + 24, f'Die Naht endet unten beim kleinsten Wert, {min(M[-1])}, und geht', size=16))
el.append(text(GX, FY + 46, 'von dort nach oben, immer zum kleinsten der Werte darüber.', size=16))
save('kumuliert.svg', MX + 6 * CELL + 20, FY + 60, el)


# --- spalten.svg -------------------------------------------------------------
places = [list(range(6)) for _ in range(4)]
first = [1, 2, 2, 1]
narrow = S.remove_seam(places, first)
second = [2, 2, 3, 3]                   # in the narrower grid
original = [narrow[y][x] for y, x in enumerate(second)]
C = 36


def numbers(x0, y0, grid, seam, color, light):
    out = []
    for last in (False, True):
        for y, row in enumerate(grid):
            for x, v in enumerate(row):
                on = seam[y] == x
                if on != last:
                    continue
                out.append(rect(x0 + x * C, y0 + y * C, C, C, fill=light if on else '#ffffff',
                                stroke=color if on else LINE, width=2 if on else 1.2))
                out.append(text(x0 + x * C + C / 2, y0 + y * C + C / 2 + 6, v, size=17, anchor='middle',
                                weight='600' if on else 'normal', family=MONO))
    return out


el = []
X0, Y0 = 20, 54
el.append(text(X0, Y0 - 30, 'places am Anfang', size=16, weight='600', family=MONO))
el.append(text(X0, Y0 - 10, 'die erste Naht', size=15, color=AMBER))
el += numbers(X0, Y0, places, first, AMBER, LIGHT_AMBER)
X1 = X0 + 6 * C + 70
el.append(text(X1, Y0 - 30, 'nach der ersten Naht', size=16, weight='600'))
el.append(text(X1, Y0 - 10, 'die zweite Naht', size=15, color=GREEN))
el += numbers(X1, Y0, narrow, second, GREEN, LIGHT_GREEN)
el.append(arrow((X0 + 6 * C + 12, Y0 + 2 * C), (X1 - 12, Y0 + 2 * C), NOTE, 1.5))
FY = Y0 + 4 * C + 32
el.append(text(X0, FY, f'Die zweite Naht liegt im schmaleren Raster in den', size=16))
el.append(text(X0, FY + 22, f'Spalten {", ".join(map(str, second[:-1]))} und {second[-1]}. Die Zahlen darin sind ihre', size=16))
el.append(text(X0, FY + 44, f'Spalten im Bild vom Anfang: {", ".join(map(str, original[:-1]))} und {original[-1]}.', size=16))
save('spalten.svg', X1 + 5 * C + 20, FY + 58, el)


# --- vorwaerts.svg -----------------------------------------------------------
P = 40                                   # a pixel
NAMES = [['a', 'b', 'c'], ['d', 'p', 'e']]
CASES = [('L', 0, [((1, 0), (1, 2)), ((0, 1), (1, 0))], '|e − d| + |b − d|'),
         ('U', 1, [((1, 0), (1, 2))], '|e − d|'),
         ('R', 2, [((1, 0), (1, 2)), ((0, 1), (1, 2))], '|e − d| + |b − e|')]
W_PANEL = 3 * P + 50
el = []
X0, Y0 = 16, 58
for n, (side, above, edges, formula) in enumerate(CASES):
    x0 = X0 + n * W_PANEL
    el.append(math(f'C_{side}', x0 + 1.5 * P, Y0 - 22, size=19, anchor='middle'))
    gone = {(0, above), (1, 1)}
    for r in range(2):
        for c in range(3):
            off = (r, c) in gone
            el.append(rect(x0 + c * P, Y0 + r * P, P, P, fill=LINE if off else '#ffffff', stroke=NOTE if off else TEXT,
                           width=1.2))
            el.append(text(x0 + c * P + P / 2, Y0 + r * P + P / 2 + 7, NAMES[r][c], size=18, anchor='middle',
                           color=NOTE if off else TEXT, family=MONO))
    for (r1, c1), (r2, c2) in edges:
        p = (x0 + c1 * P + P / 2, Y0 + r1 * P + P / 2)
        q = (x0 + c2 * P + P / 2, Y0 + r2 * P + P / 2)
        if r1 == r2:                    # d and e become neighbours: an arc under the row
            el.append(f'<path d="M {p[0] + 2:.1f} {p[1] + 13:.1f} Q {(p[0] + q[0]) / 2:.1f} {p[1] + 46:.1f} {q[0] - 2:.1f} {q[1] + 13:.1f}" '
                      f'fill="none" stroke="{RED}" stroke-width="3" stroke-linecap="round"/>')
        else:                           # b comes to stand above d or e
            import math as m
            a = m.atan2(q[1] - p[1], q[0] - p[0])
            el.append(line((p[0] + 14 * m.cos(a), p[1] + 14 * m.sin(a)), (q[0] - 14 * m.cos(a), q[1] - 14 * m.sin(a)), RED, 3))
    el.append(text(x0 + 1.5 * P, Y0 + 2 * P + 56, formula, size=16, anchor='middle', family=MONO))
    el.append(text(x0 + 1.5 * P, Y0 + 2 * P + 80, f'Naht von {NAMES[0][above]} nach p', size=16, color=NOTE, anchor='middle'))
LY = Y0 + 2 * P + 122
el.append(rect(X0, LY - 15, 26, 18, fill=LINE, stroke=NOTE, width=1.2))
el.append(text(X0 + 36, LY, 'die Naht: p und ein Pixel darüber fallen weg', size=16))
el.append(line((X0, LY + 21), (X0 + 26, LY + 21), RED, 3))
el.append(text(X0 + 36, LY + 26, 'neue Nachbarn: ihr Unterschied ist, was', size=16))
el.append(text(X0 + 36, LY + 48, 'der Schritt kostet', size=16))
save('vorwaerts.svg', X0 + 3 * W_PANEL - 50 + X0, LY + 62, el)
print('kumuliert.svg spalten.svg vorwaerts.svg')
