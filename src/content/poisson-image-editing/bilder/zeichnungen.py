#!/usr/bin/env python3
"""Drawings of »Poisson Image Editing«:

- omega.svg: Figure 1 in pixels: the region Omega, its boundary (the
  neighbours outside), one pixel p and its neighbours N_p
- durchgang.svg: Equation (7) for one pixel, with numbers
- eindimensional.svg: one row of pixels: the membrane is a straight line
  between the values on the boundary; cloning keeps the differences of g and
  meets f* on the boundary
- konvergenz.svg: the largest change per sweep for the balloon (red channel),
  with omega 1 and 1.9, measured with the solution
- kachel.svg: the border of a tile: top and bottom, left and right, the
  corners; the last row and column fall away

    src/scripts/drawings python3 src/content/poisson-image-editing/bilder/zeichnungen.py

writes them into the activity's folder; then src/scripts/render-svg.rb for
each.
"""
import math as m
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
DIR = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(HERE, '..', '..', '..', 'scripts'))
sys.path.insert(0, os.path.join(DIR, 'stufen'))
from diagram_labels import math  # noqa: E402

TEXT, NOTE, BLUE, GREEN, AMBER, LINE = '#1f2937', '#6b7280', '#2b5fb4', '#16a34a', '#d97706', '#d1d5db'
HEAD = '<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="0 0 {w} {h}" width="{w}" height="{h}" font-family="IBM Plex Sans, DejaVu Sans, sans-serif">\n'


def save(name, w, h, el):
    open(os.path.join(DIR, name), 'w').write(HEAD.format(w=w, h=h) + '\n'.join(el) + '\n</svg>\n')


def text(x, y, s, size=15, color=TEXT, anchor='start', weight='normal'):
    return f'<text x="{x:.1f}" y="{y:.1f}" font-size="{size}" fill="{color}" text-anchor="{anchor}" font-weight="{weight}">{s}</text>'


def rect(x, y, w, h, fill='#ffffff', stroke=LINE, width=1, opacity=None, dash=None, rx=0):
    o = f' fill-opacity="{opacity}"' if opacity is not None else ''
    d = f' stroke-dasharray="{dash}"' if dash else ''
    return (f'<rect x="{x:.1f}" y="{y:.1f}" width="{w:.1f}" height="{h:.1f}" rx="{rx}" fill="{fill}" '
            f'stroke="{stroke}" stroke-width="{width}"{o}{d}/>')


def line(p, q, color=LINE, width=1.5, dash=None):
    d = f' stroke-dasharray="{dash}"' if dash else ''
    return f'<line x1="{p[0]:.1f}" y1="{p[1]:.1f}" x2="{q[0]:.1f}" y2="{q[1]:.1f}" stroke="{color}" stroke-width="{width}"{d}/>'


def dot(x, y, color, r=4.5):
    return f'<circle cx="{x:.1f}" cy="{y:.1f}" r="{r}" fill="{color}"/>'


# --- omega.svg ---------------------------------------------------------------
C, COLS, ROWS, X0, Y0 = 34, 10, 7, 25, 16
inside = {(x, y) for y in range(ROWS) for x in range(COLS)
          if ((x - 4.6) / 3.3) ** 2 + ((y - 3) / 2.3) ** 2 <= 1}
border = {(x, y) for y in range(ROWS) for x in range(COLS) if (x, y) not in inside
          and any((x + dx, y + dy) in inside for dx, dy in ((1, 0), (-1, 0), (0, 1), (0, -1)))}
p = (7, 2)
assert p in inside and (8, 2) in border
el = []
for y in range(ROWS):
    for x in range(COLS):
        fill, opacity = ('#ffffff', None)
        if (x, y) in inside:
            fill, opacity = AMBER, 0.3
        elif (x, y) in border:
            fill, opacity = BLUE, 0.22
        el.append(rect(X0 + x * C, Y0 + y * C, C, C, fill, LINE, 1, opacity))
for dx, dy in ((1, 0), (-1, 0), (0, 1), (0, -1)):
    q = (p[0] + dx, p[1] + dy)
    el.append(dot(X0 + (q[0] + 0.5) * C, Y0 + (q[1] + 0.5) * C, TEXT, 5))
el.append(rect(X0 + p[0] * C + 1.5, Y0 + p[1] * C + 1.5, C - 3, C - 3, 'none', TEXT, 3))
el.append(math('p', X0 + (p[0] + 0.5) * C, Y0 + (p[1] + 0.5) * C + 5, 16, anchor='middle'))
el.append(math(r'\Omega', X0 + 4.1 * C, Y0 + 3.7 * C, 22, color=AMBER))
LY = Y0 + ROWS * C + 30
el.append(rect(X0, LY - 16, 22, 22, AMBER, LINE, 1, 0.3))
el.append(math(r'\Omega', X0 + 30, LY, 16))
el.append(text(X0 + 52, LY, 'die Pixel, die neu berechnet werden'))
el.append(rect(X0, LY + 14, 22, 22, BLUE, LINE, 1, 0.22))
el.append(math(r'\partial\Omega', X0 + 30, LY + 30, 16))
el.append(text(X0 + 62, LY + 30, 'der Rand, mit festen Werten'))
el.append(dot(X0 + 11, LY + 55, TEXT, 5))
el.append(math('N_p', X0 + 30, LY + 60, 16))
el.append(text(X0 + 62, LY + 60, 'die vier Nachbarn des Pixels'))
el.append(math('f^*', X0 + 30, LY + 90, 16))
el.append(text(X0 + 62, LY + 90, 'das Bild, in das eingefügt wird'))
save('omega.svg', 390, LY + 104, el)

# --- durchgang.svg -----------------------------------------------------------
C = 54
CX, CY = 195, 30 + 1.5 * C
cells = {(0, -1): '16', (-1, 0): '12', (1, 0): '20', (0, 1): '8', (0, 0): '?'}
el = []
for (dx, dy), v in cells.items():
    x, y = CX + (dx - 0.5) * C, CY + (dy - 0.5) * C
    centre = (dx, dy) == (0, 0)
    el.append(rect(x, y, C, C, AMBER if centre else '#ffffff', TEXT if centre else NOTE, 2.5 if centre else 1.5,
                   0.3 if centre else None))
    el.append(text(x + C / 2, y + C / 2 + 7, v, 20, anchor='middle', weight='600' if centre else 'normal'))
el.append(math('p', CX + C / 2 - 12, CY + C / 2 - 8, 13))
el.append(math('b_p = -4', CX + 0.5 * C + 12, CY - C + 4, 17, color=AMBER))
FY = CY + 1.5 * C + 50
el.append(math(r'f_p = \dfrac{12 + 20 + 16 + 8 + b_p}{|N_p|} = \dfrac{52}{4} = 13', 195, FY, 19, anchor='middle'))
el.append(text(195, FY + 50, 'Gleichung (7), nach dem Pixel aufgelöst', anchor='middle', color=NOTE))
save('durchgang.svg', 390, FY + 62, el)

# --- eindimensional.svg ------------------------------------------------------
N, A, B = 21, 4, 16            # pixels 0..20, Omega from 4 to 16
X0, DX, PH = 30, 16.5, 120     # left, spacing, height of a panel
fstar = [120 + 4 * i for i in range(N)]
g = [60 + 80 * m.exp(-((i - 10) / 2.6) ** 2) for i in range(N)]
lo, hi = A - 1, B + 1          # the boundary pixels
membrane = [fstar[lo] + (fstar[hi] - fstar[lo]) * (i - lo) / (hi - lo) for i in range(N)]
cloned = [g[i] + (fstar[lo] - g[lo]) + ((fstar[hi] - g[hi]) - (fstar[lo] - g[lo])) * (i - lo) / (hi - lo)
          for i in range(N)]
assert max(cloned) < 255


def panel(top, title, values, source=None):
    out = [rect(X0 + (A - 0.5) * DX, top, (B - A + 1) * DX, PH, AMBER, 'none', 0, 0.12)]
    out.append(line((X0 - 8, top + PH), (X0 + (N - 0.5) * DX, top + PH), LINE, 1.5))
    Y = lambda v: top + PH - v / 255 * PH
    if source:
        for i in range(lo, hi + 1):
            out.append(dot(X0 + i * DX, Y(g[i]), BLUE, 3.2))
    for i in range(N):
        if A <= i <= B:
            out.append(dot(X0 + i * DX, Y(values[i]), AMBER, 4.5))
        else:
            out.append(dot(X0 + i * DX, Y(fstar[i]), TEXT, 4))
    out.append(math(r'\Omega', X0 + 10 * DX, top + PH + 20, 15, color=AMBER, anchor='middle'))
    out.append(text(X0 - 8, top - 10, title, 15, weight='600'))
    return out


el = []
el += panel(30, 'Membran, Gleichung (2)', membrane)
el.append(math('f^*', X0 + 0.5 * DX, 30 + PH - fstar[0] / 255 * PH - 12, 15))
el.append(math('f', X0 + 10 * DX, 30 + PH - membrane[10] / 255 * PH - 16, 15, color=AMBER, anchor='middle'))
T2 = 30 + PH + 70
el += panel(T2, 'Klonen, Gleichung (10)', cloned, source=True)
el.append(math('g', X0 + 7 * DX, T2 + PH - g[7] / 255 * PH + 24, 15, color=BLUE, anchor='middle'))
el.append(math('f', X0 + 14.5 * DX, T2 + PH - cloned[14] / 255 * PH - 14, 15, color=AMBER, anchor='middle'))
TY = T2 + PH + 52
el.append(text(X0 - 8, TY, 'Oben eine Gerade zwischen den Werten am Rand.'))
el.append(text(X0 - 8, TY + 22, 'Unten dieselben Sprünge von Pixel zu Pixel wie'))
el.append(text(X0 - 8, TY + 44, 'in der Quelle, aber am Rand die Werte des Ziels.'))
save('eindimensional.svg', 390, TY + 56, el)

# --- konvergenz.svg ----------------------------------------------------------
from PIL import Image  # noqa: E402
import poisson as P  # noqa: E402


def rows(im):
    return [[list(im.getpixel((x, y))) for x in range(im.width)] for y in range(im.height)]


STATIC = os.path.join(DIR, '..', '..', 'static', 'poisson-image-editing')
lake = rows(Image.open(os.path.join(STATIC, 'lake.png')).convert('RGB'))
balloon = rows(Image.open(os.path.join(STATIC, 'hot-air-balloon.png')).convert('RGB'))
src = [r[:] for r in lake]
for i in range(60):
    for j in range(60):
        src[8 + i][230 + j] = balloon[i][j]
mask = P.ellipse(320, 200, 260, 39, 24, 27)
curves = {}
for omega in (1.0, 1.9):
    f, gg = P.channel(lake, 0), P.channel(src, 0)
    b = [[P.laplacian(gg, x, y) if mask[y][x] else 0.0 for x in range(320)] for y in range(200)]
    changes = []
    while len(changes) < P.MAX_SWEEPS:
        changes.append(P.sweep(f, mask, b, omega))
        if changes[-1] < P.LIMIT:
            break
    curves[omega] = changes
print('sweeps', {k: len(v) for k, v in curves.items()})

W, H, L, T, R, BOT = 390, 270, 58, 20, 20, 52
XMAX = 1000
xs = lambda n: L + n / XMAX * (W - L - R)
ys = lambda v: T + (3 - m.log10(max(v, 0.01))) / 5 * (H - T - BOT)   # 1000 at the top, 0.01 at the bottom
el = []
for k, v in enumerate([1000, 100, 10, 1, 0.1, 0.01]):
    el.append(line((L, ys(v)), (W - R, ys(v)), LINE, 1))
    el.append(text(L - 8, ys(v) + 5, f'{v:,}'.replace(',', '.') if v >= 1 else str(v).replace('.', ','), 13, NOTE, 'end'))
for n in (0, 250, 500, 750, 1000):
    el.append(text(xs(n), H - BOT + 20, f'{n}'.replace('1000', '1.000'), 13, NOTE, 'middle'))
el.append(text((L + W - R) / 2, H - 10, 'Durchgang', 14, NOTE, 'middle'))
el.append(f'<text x="14" y="{(T + H - BOT) / 2:.1f}" font-size="14" fill="{NOTE}" text-anchor="middle" '
          f'transform="rotate(-90 14 {(T + H - BOT) / 2:.1f})">größte Änderung</text>')
for omega, color in ((1.0, BLUE), (1.9, AMBER)):
    c = curves[omega]
    step = max(1, len(c) // 300)
    pts = ' '.join(f'{xs(n + 1):.1f},{ys(v):.1f}' for n, v in list(enumerate(c))[::step] + [(len(c) - 1, c[-1])])
    el.append(f'<polyline points="{pts}" fill="none" stroke="{color}" stroke-width="2"/>')
n1, n9 = len(curves[1.0]), len(curves[1.9])
el.append(math(r'\omega = 1', xs(n1) - 4, ys(curves[1.0][-1]) - 14, 15, color=BLUE, anchor='end'))
el.append(text(xs(n1) - 4, ys(curves[1.0][-1]) - 34, f'{n1} Durchgänge', 13, BLUE, 'end'))
el.append(math(r'\omega = 1{,}9', xs(n9) + 12, ys(40), 15, color=AMBER))
el.append(text(xs(n9) + 12, ys(40) + 20, f'{n9} Durchgänge', 13, AMBER))
save('konvergenz.svg', W, H, el)

# --- kachel.svg --------------------------------------------------------------
C, COLS, ROWS, X0, Y0 = 40, 7, 5, 60, 34
el = []
for y in range(ROWS):
    for x in range(COLS):
        corner = x in (0, COLS - 1) and y in (0, ROWS - 1)
        if corner:
            fill, op = AMBER, 0.45
        elif y in (0, ROWS - 1):
            fill, op = BLUE, 0.3
        elif x in (0, COLS - 1):
            fill, op = GREEN, 0.3
        else:
            fill, op = '#ffffff', None
        el.append(rect(X0 + x * C, Y0 + y * C, C, C, fill, LINE, 1, op))
el.append(math(r'\Omega', X0 + COLS * C / 2, Y0 + ROWS * C / 2 + 8, 22, anchor='middle'))
# the tile: everything but the last row and column
el.append(rect(X0, Y0, (COLS - 1) * C, (ROWS - 1) * C, 'none', TEXT, 2.5))
el.append(rect(X0 + (COLS - 1) * C, Y0, C, ROWS * C, 'none', NOTE, 1.5, dash='5 4'))
el.append(rect(X0, Y0 + (ROWS - 1) * C, (COLS - 1) * C, C, 'none', NOTE, 1.5, dash='5 4'))
el.append(text(X0, Y0 - 12, 'die Kachel', 14, TEXT, weight='600'))
el.append(text(X0 + COLS * C, Y0 - 12, 'fällt weg', 14, NOTE, 'end'))
LY = Y0 + ROWS * C + 34
for k, (fill, op, label) in enumerate([(BLUE, 0.3, 'oben und unten: Mittelwert von beiden'),
                                       (GREEN, 0.3, 'links und rechts: Mittelwert von beiden'),
                                       (AMBER, 0.45, 'die Ecken: Mittelwert aller vier')]):
    el.append(rect(16, LY + k * 28 - 16, 20, 20, fill, LINE, 1, op))
    el.append(text(46, LY + k * 28, label))
el.append(text(16, LY + 3 * 28 + 4, 'Die letzte Zeile ist danach gleich der ersten,', color=NOTE))
el.append(text(16, LY + 3 * 28 + 26, 'die letzte Spalte gleich der ersten Spalte.', color=NOTE))
save('kachel.svg', 390, LY + 3 * 28 + 38, el)
