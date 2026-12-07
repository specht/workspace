#!/usr/bin/env python3
"""Drawings of »Ein Gesicht wird ein anderes«, all points computed with the
formulas of the paper (stufen/morph.py):

- strecke.svg: the distance of a pixel to a segment, in the three regions of
  the footnote (before P, beside the segment, behind Q)
- zwei-linien-wide.svg, zwei-linien.svg: two pairs of lines; each line
  proposes its own X', and X' is their weighted mean, nearer the proposal of
  the nearer line; side by side for the desktop, one above the other for
  narrow screens
- gewicht.svg: equation (4) over the distance, for two lengths of line, with
  a = 1, b = 2, p = 0.5 as in the runners
- linien-t-wide.svg, linien-t.svg: the 57 lines of lines.json at t = 0, 0.5
  and 1, in a row and in a column

    src/content/morphing/bilder/zeichnungen.py

then src/scripts/render-svg.rb for each.
"""
import json
import math as m
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, '..', '..', '..', '..'))
sys.path.insert(0, os.path.join(REPO, 'src', 'scripts'))
sys.path.insert(0, os.path.join(HERE, '..', 'stufen'))
from diagram_labels import math, right_angle  # noqa: E402
from morph import uv, source_point, distance_to_line, weight, interpolate_lines  # noqa: E402

OUT = os.path.dirname(HERE)
TEXT, NOTE, BLUE, GREEN, AMBER, LINE = '#1f2937', '#6b7280', '#2b5fb4', '#16a34a', '#d97706', '#d1d5db'
HEAD = '<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="0 0 {w} {h}" width="{w}" height="{h}" font-family="IBM Plex Sans, DejaVu Sans, sans-serif">\n'
A, B, P = 1.0, 2.0, 0.5


def save(name, w, h, el):
    open(os.path.join(OUT, name), 'w').write(HEAD.format(w=w, h=h) + '\n'.join(el) + '\n</svg>\n')


def text(x, y, s, size=15, color=TEXT, anchor='start', weight='normal'):
    return f'<text x="{x:.1f}" y="{y:.1f}" font-size="{size}" fill="{color}" text-anchor="{anchor}" font-weight="{weight}">{s}</text>'


def arrow(p, q, color, width=3):
    a = m.atan2(q[1] - p[1], q[0] - p[0])
    hx, hy = q[0] - 13 * m.cos(a), q[1] - 13 * m.sin(a)
    l = (hx + 6 * m.sin(a), hy - 6 * m.cos(a)); r = (hx - 6 * m.sin(a), hy + 6 * m.cos(a))
    return (f'<line x1="{p[0]:.1f}" y1="{p[1]:.1f}" x2="{hx:.1f}" y2="{hy:.1f}" stroke="{color}" stroke-width="{width}"/>'
            f'<polygon points="{q[0]:.1f},{q[1]:.1f} {l[0]:.1f},{l[1]:.1f} {r[0]:.1f},{r[1]:.1f}" fill="{color}"/>')


def line(p, q, color, width=2, dash=None):
    d = f' stroke-dasharray="{dash}"' if dash else ''
    return f'<line x1="{p[0]:.1f}" y1="{p[1]:.1f}" x2="{q[0]:.1f}" y2="{q[1]:.1f}" stroke="{color}" stroke-width="{width}"{d}/>'


def dot(p, color, r=6):
    return f'<circle cx="{p[0]:.1f}" cy="{p[1]:.1f}" r="{r}" fill="{color}"/>'


# --- strecke.svg -------------------------------------------------------------
el = []
Pp, Qp = (150, 140), (330, 140)
for x in (Pp[0], Qp[0]):
    el.append(line((x, 40), (x, 236), LINE, 1.5, '6 5'))
el.append(math(r'u < 0', 52, 30, color=NOTE))
el.append(math(r'0 \le u \le 1', 198, 30, color=NOTE))
el.append(math(r'u > 1', 380, 30, color=NOTE))
el.append(arrow(Pp, Qp, BLUE))
el.append(dot(Pp, BLUE, 5))
el.append(math('P', Pp[0] - 10, Pp[1] + 30, color=BLUE))
el.append(math('Q', Qp[0] - 6, Qp[1] + 30, color=BLUE))
for X, name in [((70, 200), 'X_1'), ((250, 70), 'X_2'), ((405, 195), 'X_3')]:
    u, v = uv(X, Pp, Qp)
    if u < 0:
        to = Pp
    elif u > 1:
        to = Qp
    else:
        to = (Pp[0] + u * (Qp[0] - Pp[0]), Pp[1])
        el.append(right_angle(to[0], to[1], 1, 0, 0, -1, color=AMBER))
    el.append(line(X, to, AMBER, 2, '6 4'))
    el.append(dot(X, AMBER, 7))
    el.append(math(name, X[0] + 12, X[1] + 6, color=AMBER))
for x, a, b in [(75, 'vor P:', 'Abstand zu P'), (240, 'daneben:', 'Betrag von v'), (405, 'hinter Q:', 'Abstand zu Q')]:
    el.append(text(x, 266, a, color=NOTE, anchor='middle'))
    el.append(text(x, 286, b, color=NOTE, anchor='middle'))
save('strecke.svg', 480, 296, el)

# --- zwei-linien.svg ---------------------------------------------------------
W2, H2 = 720, 360
dst = [((50, 290), (190, 290)), ((260, 110), (260, 280))]
src = [((30, 250), (150, 220)), ((220, 80), (300, 310))]
X = (140, 230)
props, ws = [], []
for (pd, qd), (ps, qs) in zip(dst, src):
    u, v = uv(X, pd, qd)
    props.append(source_point(u, v, ps, qs))
    ws.append(weight(m.dist(pd, qd), distance_to_line(X, pd, qd), A, B, P))
Xs = (sum(p[0] * w for p, w in zip(props, ws)) / sum(ws), sum(p[1] * w for p, w in zip(props, ws)) / sum(ws))
share = [w / sum(ws) for w in ws]
left = [text(180, 34, 'Das Bild, das entsteht', weight='600', anchor='middle')]
for k, (c, (p, q)) in enumerate(zip([BLUE, GREEN], dst)):
    left.append(arrow(p, q, c))
    left.append(math(f'L_{k + 1}', (p[0] + q[0]) / 2 - 10 + (18 if k else 0), (p[1] + q[1]) / 2 + (28 if not k else 6), color=c))
left.append(dot(X, AMBER, 7))
left.append(math('X', X[0] + 12, X[1] + 6, color=AMBER))
# the source image, drawn at x 370 to 720
ox = 370
right = [text(ox + 180, 34, 'Das Quellbild', weight='600', anchor='middle')]
for k, (c, (p, q)) in enumerate(zip([BLUE, GREEN], src)):
    p, q = (p[0] + ox, p[1]), (q[0] + ox, q[1])
    right.append(arrow(p, q, c))
    right.append(math(f"L'_{k + 1}", (p[0] + q[0]) / 2 - 10 + (22 if k else 0), (p[1] + q[1]) / 2 + (30 if not k else 6), color=c))
P1, P2, XS = (props[0][0] + ox, props[0][1]), (props[1][0] + ox, props[1][1]), (Xs[0] + ox, Xs[1])
right.append(line(P1, P2, NOTE, 1.5, '4 4'))
for pt, c, name, dx in [(P1, BLUE, "X'_1", -42), (P2, GREEN, "X'_2", 12)]:
    right.append(f'<circle cx="{pt[0]:.1f}" cy="{pt[1]:.1f}" r="6" fill="none" stroke="{c}" stroke-width="2.5"/>')
    right.append(math(name, pt[0] + dx, pt[1] + 6, color=c))
right.append(dot(XS, AMBER, 7))
right.append(math("X'", XS[0] + 12, XS[1] - 4, color=AMBER))
right.append(text(ox + 20, H2 - 12, f'Gewichte: {share[0] * 100:.0f} % und {share[1] * 100:.0f} %', color=NOTE))
save('zwei-linien-wide.svg', W2, H2, left + [line((W2 / 2, 20), (W2 / 2, H2 - 10), LINE, 1.5)] + right)
save('zwei-linien.svg', 360, 2 * H2 - 20, left + [line((10, H2 - 20), (350, H2 - 20), LINE, 1.5), f'<g transform="translate({-ox}, {H2 - 30})">']
     + right + ['</g>'])
print('zwei-linien shares', share)

# --- gewicht.svg -------------------------------------------------------------
el = []
X0, Y0, SX, SY = 52, 266, 40, 3.2      # d from 0 to 10, w from 0 to 64
el.append(line((X0, Y0), (X0 + 10 * SX + 14, Y0), TEXT, 1.5))
el.append(line((X0, Y0), (X0, Y0 - 64 * SY - 14), TEXT, 1.5))
for d in range(0, 11, 2):
    el.append(line((X0 + d * SX, Y0), (X0 + d * SX, Y0 + 6), TEXT, 1.5))
    el.append(text(X0 + d * SX, Y0 + 26, str(d), anchor='middle'))
for w in range(0, 65, 16):
    el.append(line((X0 - 6, Y0 - w * SY), (X0, Y0 - w * SY), TEXT, 1.5))
    el.append(text(X0 - 10, Y0 - w * SY + 5, str(w), anchor='end'))
    if w:
        el.append(line((X0, Y0 - w * SY), (X0 + 10 * SX, Y0 - w * SY), LINE, 1))
el.append(text(X0 + 5 * SX, Y0 + 52, 'Abstand zur Linie in Pixeln', anchor='middle', color=NOTE))
el.append(math('w', X0 + 10, Y0 - 64 * SY - 12))
for length, c in [(64, BLUE), (16, GREEN)]:
    pts = ' '.join(f'{X0 + d / 10 * SX:.1f},{Y0 - weight(length, d / 10, A, B, P) * SY:.1f}' for d in range(0, 101))
    el.append(f'<polyline points="{pts}" fill="none" stroke="{c}" stroke-width="2.5"/>')
for k, (c, lab) in enumerate([(BLUE, 'Linie der Länge 64'), (GREEN, 'Linie der Länge 16')]):
    y = Y0 - 42 * SY + k * 26
    el.append(line((X0 + 3.6 * SX, y - 5), (X0 + 3.6 * SX + 26, y - 5), c, 2.5))
    el.append(text(X0 + 3.6 * SX + 34, y, lab))
el.append(math(r'a = 1,\; b = 2,\; p = 0{,}5', X0 + 3.6 * SX, Y0 - 55 * SY, color=NOTE))
save('gewicht.svg', 480, 330, el)

# --- linien-t.svg ------------------------------------------------------------
data = json.load(open(os.path.join(REPO, 'src/static/morphing/lines.json')))
S, PAD = 0.86, 14
side = 256 * S
panels = []
for t, c in [(0, BLUE), (0.5, GREEN), (1, AMBER)]:
    el = [f'<rect x="0" y="40" width="{side:.1f}" height="{side:.1f}" rx="6" fill="none" stroke="{LINE}" stroke-width="1.5"/>',
          math(f't = {t}'.replace('.', '{,}'), side / 2 - 22, 28, color=c)]
    for p, q in interpolate_lines(data['a'], data['b'], t):
        el.append(line((p[0] * S, 40 + p[1] * S), (q[0] * S, 40 + q[1] * S), c, 2))
    panels.append(el)
row, column = [], []
for k, el in enumerate(panels):
    row += [f'<g transform="translate({PAD + k * (side + 2 * PAD):.1f}, 0)">'] + el + ['</g>']
    column += [f'<g transform="translate({PAD}, {k * (side + 54):.1f})">'] + el + ['</g>']
save('linien-t-wide.svg', round(3 * (side + 2 * PAD)), round(40 + side + 14), row)
save('linien-t.svg', round(side + 2 * PAD), round(3 * (side + 54) - 4), column)
