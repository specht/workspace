#!/usr/bin/env python3
"""Drawings of »Median Cut und Dithering«:

- abstand.svg: two colours as points in the red-green plane, their
  differences as the sides of a right triangle (blue is the third)
- naechste.svg: one colour, a palette of four, the squared distance to each,
  the nearest marked
- grob.svg: Phase 1, values rounded down to a multiple of 8 on a number line
- teilen.svg: a box split at the median: colours sorted by red, halved

    src/content/median-cut-dithering/bilder/zeichnungen.py

writes them into the activity's folder; then src/scripts/render-svg.rb for
each. Colours of the content are rgb(…), the same in both modes.
"""
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, '..', '..', '..', 'scripts'))
from diagram_labels import math, code  # noqa: E402

OUT = os.path.dirname(HERE)
TEXT, NOTE, BLUE, GREEN, AMBER, LINE, RED = '#1f2937', '#6b7280', '#2b5fb4', '#16a34a', '#d97706', '#d1d5db', '#dc2626'
HEAD = '<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="0 0 {w} {h}" width="{w}" height="{h}" font-family="IBM Plex Sans, DejaVu Sans, sans-serif">\n'


def save(name, w, h, el):
    open(os.path.join(OUT, name), 'w').write(HEAD.format(w=w, h=h) + '\n'.join(el) + '\n</svg>\n')


def text(x, y, s, size=15, color=TEXT, anchor='start', weight='normal'):
    return f'<text x="{x}" y="{y}" font-size="{size}" fill="{color}" text-anchor="{anchor}" font-weight="{weight}">{s}</text>'


def swatch(x, y, c, size=34, outline=TEXT, width=1.2):
    return f'<rect x="{x}" y="{y}" width="{size}" height="{size}" rx="4" fill="rgb({c[0]},{c[1]},{c[2]})" stroke="{outline}" stroke-width="{width}"/>'


# --- abstand.svg -------------------------------------------------------------
el = []
X0, Y0, S = 64, 290, 0.95          # plane: red to the right, green up, 0..255
P = lambda r, g: (X0 + r * S, Y0 - g * S)
el.append(f'<line x1="{X0}" y1="{Y0}" x2="{X0 + 255 * S + 20}" y2="{Y0}" stroke="{LINE}" stroke-width="1.5"/>')
el.append(f'<line x1="{X0}" y1="{Y0}" x2="{X0}" y2="{Y0 - 255 * S - 20}" stroke="{LINE}" stroke-width="1.5"/>')
el.append(text(X0 + 255 * S + 10, Y0 + 24, 'Rot →', color=NOTE, anchor='end'))
el.append(text(X0 - 12, Y0 - 255 * S - 6, 'Grün ↑', color=NOTE, anchor='start'))
a, b = (60, 50, 40), (220, 170, 40)
pa, pb = P(a[0], a[1]), P(b[0], b[1])
corner = P(b[0], a[1])
el.append(f'<line x1="{pa[0]:.1f}" y1="{pa[1]:.1f}" x2="{corner[0]:.1f}" y2="{corner[1]:.1f}" stroke="{GREEN}" stroke-width="2.5"/>')
el.append(f'<line x1="{corner[0]:.1f}" y1="{corner[1]:.1f}" x2="{pb[0]:.1f}" y2="{pb[1]:.1f}" stroke="{GREEN}" stroke-width="2.5"/>')
el.append(f'<line x1="{pa[0]:.1f}" y1="{pa[1]:.1f}" x2="{pb[0]:.1f}" y2="{pb[1]:.1f}" stroke="{BLUE}" stroke-width="2.5" stroke-dasharray="7 5"/>')
el.append(math(r'r_b - r_a = 160', (pa[0] + corner[0]) / 2 - 55, corner[1] + 26, color=GREEN))
el.append(math(r'g_b - g_a = 120', corner[0] + 12, (corner[1] + pb[1]) / 2 + 6, color=GREEN))
el.append(math(r'd = 160^2 + 120^2 + 0^2', X0 + 14, 100, color=BLUE))
for p, c, name in [(pa, a, 'a'), (pb, b, 'b')]:
    el.append(f'<circle cx="{p[0]:.1f}" cy="{p[1]:.1f}" r="13" fill="rgb({c[0]},{c[1]},{c[2]})" stroke="{TEXT}" stroke-width="1.5"/>')
    el.append(math(name, p[0] - 5, p[1] - 20))
el.append(text(10, 350, 'a = [60, 50, 40], b = [220, 170, 40]'))
el.append(text(10, 374, 'Blau ist gleich, also 0.', color=NOTE))
el.append(text(10, 398, 'Ohne Wurzel: d = 40.000', color=NOTE))
save('abstand.svg', 400, 410, el)

# --- naechste.svg ------------------------------------------------------------
el = []
color = (200, 120, 60)
palette = [(0, 0, 0), (255, 0, 0), (255, 255, 0), (255, 255, 255)]
dist = lambda p, q: sum((x - y) ** 2 for x, y in zip(p, q))
best = min(range(4), key=lambda i: dist(color, palette[i]))
el.append(swatch(16, 110, color, 70))
el.append(text(51, 205, '[200, 120, 60]', anchor='middle'))
for i, p in enumerate(palette):
    y = 30 + i * 62
    x = 180
    stroke, width = (AMBER, 4) if i == best else (TEXT, 1.2)
    el.append(f'<line x1="88" y1="145" x2="{x - 6}" y2="{y + 20}" stroke="{AMBER if i == best else LINE}" stroke-width="{3 if i == best else 1.5}"/>')
    el.append(swatch(x, y, p, 40, stroke, width))
    el.append(text(x + 56, y + 18, f'[{p[0]}, {p[1]}, {p[2]}]'))
    el.append(text(x + 56, y + 38, f'Abstand {dist(color, p):,}'.replace(',', '.'), color=AMBER if i == best else NOTE, weight='600' if i == best else 'normal'))
save('naechste.svg', 380, 270, el)

# --- grob.svg ----------------------------------------------------------------
el = []
X0, Y, S = 24, 110, 8.4
el.append(f'<line x1="{X0}" y1="{Y}" x2="{X0 + 40 * S}" y2="{Y}" stroke="{TEXT}" stroke-width="1.5"/>')
for v in range(0, 41):
    big = v % 8 == 0
    el.append(f'<line x1="{X0 + v * S}" y1="{Y - (9 if big else 4)}" x2="{X0 + v * S}" y2="{Y + (9 if big else 4)}" stroke="{TEXT if big else NOTE}" stroke-width="{2 if big else 1}"/>')
    if big:
        el.append(text(X0 + v * S, Y + 30, str(v), anchor='middle'))
for v in (7, 13, 21, 39):
    to = v - v % 8
    x1, x2 = X0 + v * S, X0 + to * S
    el.append(f'<path d="M {x1} {Y - 12} C {x1} {Y - 52}, {x2} {Y - 52}, {x2} {Y - 14}" fill="none" stroke="{BLUE}" stroke-width="2"/>')
    el.append(f'<polygon points="{x2},{Y - 10} {x2 - 5},{Y - 20} {x2 + 5},{Y - 20}" fill="{BLUE}"/>')
    el.append(f'<circle cx="{x1}" cy="{Y}" r="5" fill="{BLUE}"/>')
    el.append(text(x1, Y - 58, str(v), color=BLUE, anchor='middle'))
save('grob.svg', 384, 160, el)

# --- teilen.svg --------------------------------------------------------------
el = []
colors = [(30, 60, 90), (240, 200, 40), (90, 140, 60), (200, 40, 50), (150, 100, 170), (250, 120, 60)]
order = sorted(colors, key=lambda c: c[0])
el.append(text(30, 30, 'Eine Box mit sechs Farben', color=NOTE))
for i, c in enumerate(colors):
    el.append(swatch(30 + i * 64, 44, c, 46))
    el.append(text(53 + i * 64, 112, str(c[0]), anchor='middle', color=NOTE))
el.append(text(30, 140, 'Rot reicht von 30 bis 250: die längste Seite.', color=NOTE))
el.append(text(30, 186, 'nach Rot sortiert, am Median geteilt', color=NOTE))
for i, c in enumerate(order):
    x = 30 + i * 64 + (26 if i >= 3 else 0)
    el.append(swatch(x, 200, c, 46))
    el.append(text(x + 23, 268, str(c[0]), anchor='middle'))
mx = 30 + 3 * 64 + 5
el.append(f'<line x1="{mx}" y1="190" x2="{mx}" y2="280" stroke="{RED}" stroke-width="2.5" stroke-dasharray="6 4"/>')
el.append(text(30 + 1.5 * 64, 302, 'untere Hälfte', anchor='middle', color=BLUE))
el.append(text(30 + 4.5 * 64 + 26, 302, 'obere Hälfte', anchor='middle', color=BLUE))
save('teilen.svg', 446, 314, el)
