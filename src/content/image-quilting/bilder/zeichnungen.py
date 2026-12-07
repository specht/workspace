#!/usr/bin/env python3
"""Drawings of »Image Quilting«:

- ueberlappung.svg: blocks placed in raster order, the new block overlaps
  its left and its top neighbour; the L-shaped overlap with the corner
  counted once
- gleichung.svg: Equation (1) worked through: an error surface e (5 rows,
  3 columns), the cumulative E, the cheapest path from bottom to top
- nahtlos.svg: the seamless quilt as a torus: the last column of blocks
  sticks out to the right and lands on the first column, the last row on
  the first row

    src/content/image-quilting/bilder/zeichnungen.py

then src/scripts/render-svg.rb for each.
"""
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, '..', '..', '..', '..'))
sys.path.insert(0, os.path.join(REPO, 'src', 'scripts'))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), 'stufen'))
from diagram_labels import math, code  # noqa: E402,F401
import quilting as Q  # noqa: E402

OUT = os.path.dirname(HERE)
TEXT, NOTE, BLUE, GREEN, AMBER, LINE, RED = '#1f2937', '#6b7280', '#2b5fb4', '#16a34a', '#d97706', '#d1d5db', '#dc2626'
LIGHT_BLUE, LIGHT_AMBER, LIGHT_GREEN = 'rgb(219,231,250)', 'rgb(253,230,190)', 'rgb(209,240,218)'
HEAD = '<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="0 0 {w} {h}" width="{w}" height="{h}" font-family="IBM Plex Sans, DejaVu Sans, sans-serif">\n'


def save(name, w, h, el):
    open(os.path.join(OUT, name), 'w').write(HEAD.format(w=w, h=h) + '\n'.join(el) + '\n</svg>\n')


def text(x, y, s, size=15, color=TEXT, anchor='start', weight='normal', family=None):
    f = f' font-family="{family}"' if family else ''
    return f'<text x="{x:.1f}" y="{y:.1f}" font-size="{size}" fill="{color}" text-anchor="{anchor}" font-weight="{weight}"{f}>{s}</text>'


def rect(x, y, w, h, fill='none', stroke=TEXT, width=1.5, dash=None, opacity=None):
    d = f' stroke-dasharray="{dash}"' if dash else ''
    o = f' fill-opacity="{opacity}"' if opacity is not None else ''
    return f'<rect x="{x:.1f}" y="{y:.1f}" width="{w:.1f}" height="{h:.1f}" fill="{fill}" stroke="{stroke}" stroke-width="{width}"{d}{o}/>'


def line(p, q, color, width=2, dash=None):
    d = f' stroke-dasharray="{dash}"' if dash else ''
    return f'<line x1="{p[0]:.1f}" y1="{p[1]:.1f}" x2="{q[0]:.1f}" y2="{q[1]:.1f}" stroke="{color}" stroke-width="{width}"{d}/>'


def arrow(p, q, color, width=2, size=10):
    import math as m
    a = m.atan2(q[1] - p[1], q[0] - p[0])
    l = (q[0] - size * m.cos(a) + size * 0.5 * m.sin(a), q[1] - size * m.sin(a) - size * 0.5 * m.cos(a))
    r = (q[0] - size * m.cos(a) - size * 0.5 * m.sin(a), q[1] - size * m.sin(a) + size * 0.5 * m.cos(a))
    end = (q[0] - size * 0.8 * m.cos(a), q[1] - size * 0.8 * m.sin(a))
    return (line(p, end, color, width) +
            f'<polygon points="{q[0]:.1f},{q[1]:.1f} {l[0]:.1f},{l[1]:.1f} {r[0]:.1f},{r[1]:.1f}" fill="{color}"/>')


def curved_arrow(p0, c1, c2, p3, color, width=2, size=10):
    """a cubic Bézier from p0 to p3 whose head follows the end tangent (c2 to
    p3), with the tip exactly on p3; the stroke stops inside the head"""
    import math as m
    a = m.atan2(p3[1] - c2[1], p3[0] - c2[0])
    dx, dy = size * 0.8 * m.cos(a), size * 0.8 * m.sin(a)
    end, c2s = (p3[0] - dx, p3[1] - dy), (c2[0] - dx, c2[1] - dy)
    l = (p3[0] - size * m.cos(a) + size * 0.5 * m.sin(a), p3[1] - size * m.sin(a) - size * 0.5 * m.cos(a))
    r = (p3[0] - size * m.cos(a) - size * 0.5 * m.sin(a), p3[1] - size * m.sin(a) + size * 0.5 * m.cos(a))
    return (f'<path d="M {p0[0]:.1f} {p0[1]:.1f} C {c1[0]:.1f} {c1[1]:.1f}, {c2s[0]:.1f} {c2s[1]:.1f}, '
            f'{end[0]:.1f} {end[1]:.1f}" fill="none" stroke="{color}" stroke-width="{width}"/>'
            f'<polygon points="{p3[0]:.1f},{p3[1]:.1f} {l[0]:.1f},{l[1]:.1f} {r[0]:.1f},{r[1]:.1f}" fill="{color}"/>')


MONO = '0xProto, DejaVu Sans Mono, monospace'

# --- ueberlappung.svg --------------------------------------------------------
# blocks of 6 units with an overlap of 1 unit, step 5; unit 20 px
U, STEP, SIZE, OV = 20, 5, 6, 1
X0, Y0 = 20, 20
el = []
placed = [(0, 0), (0, 1), (0, 2), (1, 0)]
for r, c in placed:
    el.append(rect(X0 + c * STEP * U, Y0 + r * STEP * U, SIZE * U, SIZE * U, fill=LIGHT_BLUE, stroke=BLUE, width=1.5, opacity=0.55))
for r, c in placed:
    el.append(rect(X0 + c * STEP * U, Y0 + r * STEP * U, SIZE * U, SIZE * U, stroke=BLUE, width=1.5))
nx, ny = X0 + STEP * U, Y0 + STEP * U        # the new block at row 1, column 1
el.append(rect(nx, ny, OV * U, SIZE * U, fill=LIGHT_AMBER))                 # left strip
el.append(rect(nx + OV * U, ny, (SIZE - OV) * U, OV * U, fill=LIGHT_AMBER))  # top strip without the corner
el.append(rect(nx, ny, OV * U, OV * U, fill=AMBER, opacity=0.55, stroke='none'))
el.append(rect(nx, ny, SIZE * U, SIZE * U, stroke=AMBER, width=3))
for r, c in placed:
    el.append(text(X0 + c * STEP * U + SIZE * U / 2 + (OV * U / 2 if c else 0), Y0 + r * STEP * U + 62 + (OV * U / 2 if r else 0),
                   f'{placed.index((r, c)) + 1}', size=17, color=BLUE, anchor='middle', weight='600'))
el.append(text(nx + (SIZE + OV) * U / 2, ny + (SIZE + OV) * U / 2 + 6, 'neu', size=17, color=AMBER, anchor='middle', weight='600'))
el.append(text(nx + SIZE * U + 8, ny + OV * U / 2 + 5, 'oben', color=AMBER, weight='600'))
el.append(text(nx - 6, ny + SIZE * U - 8, 'links', color=AMBER, anchor='end', weight='600'))
LY = Y0 + (STEP + SIZE) * U + 30
el.append(text(X0, LY, 'Der neue Block liegt links über Block 4 und'))
el.append(text(X0, LY + 20, 'oben unter Block 2. Die dunkle Ecke gehört zu'))
el.append(text(X0, LY + 40, 'beiden Streifen und zählt nur einmal.'))
save('ueberlappung.svg', X0 + 2 * STEP * U + SIZE * U + 50, LY + 52, el)


# --- gleichung.svg -----------------------------------------------------------
e = [[4, 1, 5], [2, 6, 3], [7, 2, 8], [3, 9, 1], [6, 4, 2]]
E = Q.cumulative(e)
path = Q.cut(E)
CELL = 38


def grid(x0, y0, values, title, sub):
    out = [text(x0 + 1.5 * CELL, y0 - 30, title, size=17, anchor='middle', weight='600'),
           text(x0 + 1.5 * CELL, y0 - 10, sub, size=13, color=NOTE, anchor='middle')]
    for i, row in enumerate(values):
        for j, v in enumerate(row):
            on = path[i] == j
            out.append(rect(x0 + j * CELL, y0 + i * CELL, CELL, CELL, fill=LIGHT_GREEN if on else '#ffffff',
                            stroke=GREEN if on else LINE, width=2 if on else 1.2))
            out.append(text(x0 + j * CELL + CELL / 2, y0 + i * CELL + CELL / 2 + 6, v, size=17, anchor='middle',
                            color=TEXT, weight='600' if on else 'normal', family=MONO))
    return out


el = []
GX, GY = 40, 60
el += grid(GX, GY, e, 'e', 'Fehler je Pixel')
EX = GX + 3 * CELL + 120
el += grid(EX, GY, E, 'E', 'Summe von oben')
# one worked step: E[2][1] = e[2][1] + min(E[1][0], E[1][1], E[1][2])
for j in range(3):
    pass
el.append(arrow((GX + 3 * CELL + 18, GY + 2.5 * CELL), (EX - 14, GY + 2.5 * CELL), NOTE, 1.5))
el.append(text(GX + 3 * CELL + 60, GY + 2.5 * CELL - 10, 'Gleichung (1)', size=13, color=NOTE, anchor='middle'))
for i in range(1, len(E)):
    j = path[i]
    el.append(line((EX + path[i - 1] * CELL + CELL / 2, GY + (i - 1) * CELL + CELL / 2 + 12),
                   (EX + j * CELL + CELL / 2, GY + i * CELL + CELL / 2 - 12), GREEN, 2.5))
FY = GY + 5 * CELL + 34
el.append(text(GX, FY, f'Zeile 3, Mitte: {e[2][1]} + min({E[1][0]}, {E[1][1]}, {E[1][2]}) = {E[2][1]}', size=15, family=MONO))
el.append(text(GX, FY + 24, f'Der Weg endet unten beim kleinsten Wert, {min(E[-1])},', size=15))
el.append(text(GX, FY + 46, 'und geht von dort nach oben, immer zum kleinsten', size=15))
el.append(text(GX, FY + 68, 'der drei Felder darüber.', size=15))
save('gleichung.svg', 440, FY + 84, el)


# --- nahtlos.svg -------------------------------------------------------------
U, STEP, SIZE, OV = 18, 5, 6, 1
COLS, ROWS = 4, 3
W, H = COLS * STEP * U, ROWS * STEP * U
X0, Y0 = 46, 34
el = []
el.append(rect(X0, Y0, W, H, fill='#ffffff', stroke=TEXT, width=2))
for c in range(1, COLS):
    el.append(line((X0 + c * STEP * U, Y0), (X0 + c * STEP * U, Y0 + H), LINE, 1.2))
for r in range(1, ROWS):
    el.append(line((X0, Y0 + r * STEP * U), (X0 + W, Y0 + r * STEP * U), LINE, 1.2))
# where the protruding strips land: the first column and the first row
el.append(rect(X0, Y0, OV * U, H, fill=AMBER, opacity=0.35, stroke='none'))
el.append(rect(X0, Y0, W, OV * U, fill=AMBER, opacity=0.35, stroke='none'))
# the last column and the last row of blocks, each SIZE wide, sticking out by OV
for r in range(ROWS):
    el.append(rect(X0 + (COLS - 1) * STEP * U, Y0 + r * STEP * U, SIZE * U, SIZE * U, stroke=AMBER, width=2))
for c in range(COLS - 1):
    el.append(rect(X0 + c * STEP * U, Y0 + (ROWS - 1) * STEP * U, SIZE * U, SIZE * U, stroke=AMBER, width=2))
el.append(rect(X0 + W, Y0, OV * U, H + OV * U, fill=AMBER, opacity=0.35, stroke='none'))
el.append(rect(X0, Y0 + H, W, OV * U, fill=AMBER, opacity=0.35, stroke='none'))
el.append(rect(X0, Y0, W, H, stroke=TEXT, width=2.5))
# arrows: right strip to the left column (over the top, tip down onto the
# strip), bottom strip to the top row (round the left, tip right onto it)
M = OV * U / 2
el.append(curved_arrow((X0 + W + M, Y0 - 2), (X0 + W + M, Y0 - 32), (X0 + M, Y0 - 32), (X0 + M, Y0), AMBER, 2))
el.append(curved_arrow((X0 - 2, Y0 + H + M), (X0 - 32, Y0 + H + M), (X0 - 32, Y0 + M), (X0, Y0 + M), AMBER, 2))
TY = Y0 + H + OV * U + 32
el.append(text(X0 - 30, TY, 'Die letzte Spalte ragt rechts heraus und liegt'))
el.append(text(X0 - 30, TY + 20, 'dort über der ersten, die letzte Zeile unten'))
el.append(text(X0 - 30, TY + 40, 'über der ersten Zeile. Ein Pixel außerhalb ist'))
el.append(text(X0 - 30, TY + 60, 'out[y % height][x % width].', family=MONO))
save('nahtlos.svg', X0 + W + OV * U + 30, TY + 72, el)
