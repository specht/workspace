#!/usr/bin/env python3
"""Drawings of »Perlin Noise«:

- bedingungen.svg: what the smooth curve must do, without the curve: the
  value 0 at t = 0 and 1 at t = 1, horizontal at both ends
- fade.svg: the curve 3t² - 2t³ beside the straight line from 0 to 1
- gitter.svg: one cell of the grid, a gradient at each corner, the point
  (x, y) and its offsets to the corner bottom left
- betrag.svg: a stretch of noise along a line, and its absolute value with
  the kinks where noise crosses 0

    src/content/perlin-noise/bilder/zeichnungen.py
"""
import math as m
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, '..', '..', '..', 'scripts'))
from diagram_labels import math  # noqa: E402
sys.path.insert(0, os.path.join(os.path.dirname(HERE), 'stufen'))
import textures as t  # noqa: E402

OUT = os.path.dirname(HERE)
TEXT, NOTE, BLUE, GREEN, AMBER, LINE = '#1f2937', '#6b7280', '#2b5fb4', '#16a34a', '#d97706', '#d1d5db'
HEAD = '<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="0 0 {w} {h}" width="{w}" height="{h}" font-family="IBM Plex Sans, DejaVu Sans, sans-serif">\n'


def save(name, w, h, el):
    open(os.path.join(OUT, name), 'w').write(HEAD.format(w=w, h=h) + '\n'.join(el) + '\n</svg>\n')


def text(x, y, s, size=15, color=TEXT, anchor='start'):
    return f'<text x="{x}" y="{y}" font-size="{size}" fill="{color}" text-anchor="{anchor}">{s}</text>'


def arrow(x1, y1, x2, y2, color, width=2.5):
    a = m.atan2(y2 - y1, x2 - x1)
    hx, hy = x2 - 11 * m.cos(a), y2 - 11 * m.sin(a)
    l = (hx + 5 * m.sin(a), hy - 5 * m.cos(a)); r = (hx - 5 * m.sin(a), hy + 5 * m.cos(a))
    return (f'<line x1="{x1:.1f}" y1="{y1:.1f}" x2="{hx:.1f}" y2="{hy:.1f}" stroke="{color}" stroke-width="{width}"/>'
            f'<polygon points="{x2:.1f},{y2:.1f} {l[0]:.1f},{l[1]:.1f} {r[0]:.1f},{r[1]:.1f}" fill="{color}"/>')


# --- fade.svg ---
el = []
X0, Y0, S = 46, 250, 220
el.append(f'<line x1="{X0}" y1="{Y0}" x2="{X0 + S + 20}" y2="{Y0}" stroke="{LINE}" stroke-width="1.5"/>')
el.append(f'<line x1="{X0}" y1="{Y0}" x2="{X0}" y2="{Y0 - S - 20}" stroke="{LINE}" stroke-width="1.5"/>')
for v, lab in [(0, '0'), (1, '1')]:
    el.append(text(X0 + v * S, Y0 + 22, lab, anchor='middle', color=NOTE))
    el.append(text(X0 - 12, Y0 - v * S + 5, lab, anchor='end', color=NOTE))
el.append(math('t', X0 + S + 24, Y0 + 5, color=NOTE))
el.append(f'<line x1="{X0}" y1="{Y0}" x2="{X0 + S}" y2="{Y0 - S}" stroke="{NOTE}" stroke-width="2" stroke-dasharray="6 5"/>')
pts = ' '.join(f'{X0 + k / 100 * S:.1f},{Y0 - t.fade(k / 100) * S:.1f}' for k in range(101))
el.append(f'<polyline points="{pts}" fill="none" stroke="{BLUE}" stroke-width="3"/>')
for v in (0, 1):
    x, y = X0 + v * S, Y0 - v * S
    el.append(f'<line x1="{x - (0 if v == 0 else 30)}" y1="{y}" x2="{x + 30}" y2="{y}" stroke="{AMBER}" stroke-width="2"/>')
el.append(math(r'3t^2 - 2t^3', X0 + 125, Y0 - 50, color=BLUE))
el.append(text(10, 300, 'gestrichelt: geradlinig mischen,', color=NOTE))
el.append(text(10, 320, 'mit Knick an jedem Gitterpunkt', color=NOTE))
el.append(text(10, 352, 'blau: an beiden Enden waagerecht', color=BLUE))
el.append(text(10, 372, '(orange), kein Knick', color=BLUE))
save('fade.svg', 340, 384, el)

# --- bedingungen.svg ---
el = []
X0, Y0, S = 46, 250, 220
el.append(f'<line x1="{X0}" y1="{Y0}" x2="{X0 + S + 20}" y2="{Y0}" stroke="{LINE}" stroke-width="1.5"/>')
el.append(f'<line x1="{X0}" y1="{Y0}" x2="{X0}" y2="{Y0 - S - 20}" stroke="{LINE}" stroke-width="1.5"/>')
for v, lab in [(0, '0'), (1, '1')]:
    el.append(text(X0 + v * S, Y0 + 22, lab, anchor='middle', color=NOTE))
    el.append(text(X0 - 12, Y0 - v * S + 5, lab, anchor='end', color=NOTE))
el.append(math('t', X0 + S + 24, Y0 + 5, color=NOTE))
for v in (0, 1):
    x, y = X0 + v * S, Y0 - v * S
    el.append(f'<line x1="{x - (0 if v == 0 else 40)}" y1="{y}" x2="{x + (40 if v == 0 else 30)}" y2="{y}" stroke="{AMBER}" stroke-width="3"/>')
    el.append(f'<circle cx="{x}" cy="{y}" r="6" fill="{BLUE}"/>')
el.append(text(X0 + 14, Y0 - 16, 'Wert 0, waagerecht', color=BLUE))
el.append(text(X0 + S - 14, Y0 - S + 28, 'Wert 1, waagerecht', color=BLUE, anchor='end'))
el.append(text(X0 + S / 2, Y0 - S / 2 + 16, '?', size=46, color=NOTE, anchor='middle'))
save('bedingungen.svg', 340, 284, el)

# --- gitter.svg ---
el = []
O, C = (115, 270), 210      # corner bottom left in the drawing, cell size; y up in the cell
P = lambda x, y: (O[0] + x * C, O[1] - y * C)
el.append(f'<rect x="{O[0]}" y="{O[1] - C}" width="{C}" height="{C}" fill="none" stroke="{LINE}" stroke-width="2"/>')
grads = {(0, 0): (0.8, 0.5), (1, 0): (-0.4, 0.9), (0, 1): (0.9, -0.3), (1, 1): (-0.7, -0.6)}
names = {(0, 0): '(i_x, i_y)', (1, 0): '(i_x + 1, i_y)', (0, 1): '(i_x, i_y + 1)', (1, 1): '(i_x + 1, i_y + 1)'}
for (cx, cy), (gx, gy) in grads.items():
    a = P(cx, cy)
    el.append(arrow(a[0], a[1], a[0] + gx * 70, a[1] - gy * 70, BLUE))
    el.append(f'<circle cx="{a[0]}" cy="{a[1]}" r="6" fill="{TEXT}"/>')
    lx = a[0] - 10 if cx == 0 else a[0] + 10
    el.append(math(names[(cx, cy)], lx, a[1] + (28 if cy == 0 else -14), size=15, anchor='end' if cx == 0 else 'start'))
px, py = 0.62, 0.38
p = P(px, py); o = P(0, 0); k = P(px, 0)
el.append(f'<line x1="{o[0]}" y1="{o[1] + 22}" x2="{k[0]}" y2="{k[1] + 22}" stroke="{GREEN}" stroke-width="2"/>')
el.append(math('x - i_x', (o[0] + k[0]) / 2 - 30, o[1] + 44, color=GREEN, size=15))
el.append(f'<line x1="{k[0]}" y1="{k[1]}" x2="{p[0]}" y2="{p[1]}" stroke="{GREEN}" stroke-width="2" stroke-dasharray="5 4"/>')
el.append(math('y - i_y', p[0] + 10, (k[1] + p[1]) / 2 + 5, color=GREEN, size=15))
el.append(f'<circle cx="{p[0]}" cy="{p[1]}" r="7" fill="{AMBER}"/>')
el.append(math('(x, y)', p[0] - 14, p[1] - 14, color=AMBER, size=15, anchor='end'))
el.append(text(10, 352, 'An jeder Ecke ein Gradient (blau) und ein Wert d.', color=NOTE))
el.append(text(10, 374, 'corner rechnet die Gleichung einer Ecke an (x, y)', color=NOTE))
el.append(text(10, 396, 'aus, noise mischt die vier Werte.', color=NOTE))
save('gitter.svg', 470, 408, el)

# --- betrag.svg ---
el = []
W0, X1, S = 14, 426, 90
xs = [k / 400 * 6 for k in range(401)]
ys = [t.noise(x, 2.3) for x in xs]
for row, (title, f, base) in enumerate([('noise', lambda v: v, 120), ('Betrag von noise', abs, 330)]):
    el.append(f'<line x1="{W0}" y1="{base}" x2="{X1}" y2="{base}" stroke="{LINE}" stroke-width="1.5"/>')
    el.append(text(W0, base - 75, title, color=NOTE))
    pts = ' '.join(f'{W0 + x / 6 * (X1 - W0):.1f},{base - f(y) * S * 1.1:.1f}' for x, y in zip(xs, ys))
    el.append(f'<polyline points="{pts}" fill="none" stroke="{BLUE}" stroke-width="2.5"/>')
for k in range(1, len(ys)):
    if (ys[k - 1] < 0) != (ys[k] < 0):
        x = W0 + xs[k] / 6 * (X1 - W0)
        el.append(f'<line x1="{x:.1f}" y1="120" x2="{x:.1f}" y2="330" stroke="{AMBER}" stroke-width="1.5" stroke-dasharray="4 4"/>')
        el.append(f'<circle cx="{x:.1f}" cy="330" r="5" fill="{AMBER}"/>')
el.append(text(W0, 366, 'Wo noise durch 0 geht, knickt der Betrag', color=NOTE))
el.append(text(W0, 386, '(orange).', color=NOTE))
save('betrag.svg', 440, 396, el)
