#!/usr/bin/env python3
"""Drawings of »Sphere Tracing«, in a cross-section through the scene (x to
the right, y up), with real distances:

- abstand.svg: the signed distance to a sphere, outside, on and inside
- strahl.svg: Hart's Figure 2 redrawn: two rays and the unbounding spheres
  of their steps, one hits a sphere, one passes it
- torus.svg: the distance to a torus in its cross-section: first to the
  ring's centre line, then to the small circle
- mengen.svg: union, intersection and difference of two circles

    src/content/sphere-tracing/bilder/zeichnungen.py

then src/scripts/render-svg.rb for each.
"""
import math as m
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, '..', '..', '..', '..'))
sys.path.insert(0, os.path.join(REPO, 'src', 'scripts'))
from diagram_labels import math, code  # noqa: E402

OUT = os.path.dirname(HERE)
TEXT, NOTE, BLUE, GREEN, AMBER, LINE, RED = '#1f2937', '#6b7280', '#2b5fb4', '#16a34a', '#d97706', '#d1d5db', '#dc2626'
HEAD = '<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="0 0 {w} {h}" width="{w}" height="{h}" font-family="IBM Plex Sans, DejaVu Sans, sans-serif">\n'


def save(name, w, h, el):
    open(os.path.join(OUT, name), 'w').write(HEAD.format(w=w, h=h) + '\n'.join(el) + '\n</svg>\n')


def text(x, y, s, size=15, color=TEXT, anchor='start', weight='normal'):
    return f'<text x="{x:.1f}" y="{y:.1f}" font-size="{size}" fill="{color}" text-anchor="{anchor}" font-weight="{weight}">{s}</text>'


def line(p, q, color, width=2, dash=None):
    d = f' stroke-dasharray="{dash}"' if dash else ''
    return f'<line x1="{p[0]:.1f}" y1="{p[1]:.1f}" x2="{q[0]:.1f}" y2="{q[1]:.1f}" stroke="{color}" stroke-width="{width}"{d}/>'


def dot(p, color, r=5):
    return f'<circle cx="{p[0]:.1f}" cy="{p[1]:.1f}" r="{r}" fill="{color}"/>'


def circle(c, r, stroke, fill='none', width=2, dash=None):
    d = f' stroke-dasharray="{dash}"' if dash else ''
    return f'<circle cx="{c[0]:.1f}" cy="{c[1]:.1f}" r="{r:.1f}" fill="{fill}" stroke="{stroke}" stroke-width="{width}"{d}/>'


def arrow_head(p, q, color, size=10):
    a = m.atan2(q[1] - p[1], q[0] - p[0])
    l = (q[0] - size * m.cos(a) + size * 0.5 * m.sin(a), q[1] - size * m.sin(a) - size * 0.5 * m.cos(a))
    r = (q[0] - size * m.cos(a) - size * 0.5 * m.sin(a), q[1] - size * m.sin(a) + size * 0.5 * m.cos(a))
    return f'<polygon points="{q[0]:.1f},{q[1]:.1f} {l[0]:.1f},{l[1]:.1f} {r[0]:.1f},{r[1]:.1f}" fill="{color}"/>'


# --- abstand.svg -------------------------------------------------------------
el = []
C, R = (170, 130), 80
el.append(circle(C, R, BLUE, fill='rgb(219,231,250)', width=2.5))
el.append(dot(C, BLUE, 3))
for (ang, dist, label, colour, dx, dy) in [(-0.35, 70, '+0,9', GREEN, 10, 5), (2.6, 0, '0', TEXT, -12, 5),
                                           (0.75, -36, '−0,45', RED, 12, 5)]:
    on = (C[0] + R * m.cos(ang), C[1] + R * m.sin(ang))
    p = (C[0] + (R + dist) * m.cos(ang), C[1] + (R + dist) * m.sin(ang))
    if dist:
        el.append(line(on, p, colour, 2, '5 4'))
    el.append(dot(p, colour, 6))
    el.append(text(p[0] + dx, p[1] + dy, label, color=colour, anchor='end' if dx < 0 else 'start', weight='600'))
el.append(text(330, 185, 'außen: positiv', color=GREEN))
el.append(text(330, 210, 'auf der Fläche: 0', color=TEXT))
el.append(text(330, 235, 'innen: negativ', color=RED))
save('abstand.svg', 480, 250, el)


# --- strahl.svg --------------------------------------------------------------
S, X0, Y0 = 48, 20, 230                     # pixels per unit, the floor at y = 0
P = lambda x, y: (X0 + x * S, Y0 - y * S)
BALL = ((6.2, 1.6), 1.1)


def dist2(x, y):
    return min(y, m.hypot(x - BALL[0][0], y - BALL[0][1]) - BALL[1])


el = [f'<clipPath id="frame"><rect x="0" y="0" width="480" height="{Y0}"/></clipPath>']
el.append(line(P(-1, 0), P(10, 0), TEXT, 2))
el.append(circle(P(*BALL[0]), BALL[1] * S, BLUE, fill='rgb(219,231,250)', width=2.5))
eye = (0.2, 2.0)
for k, (dx, dy, colour, label) in enumerate([(1.0, -0.03, GREEN, 'Treffer'), (1.0, 0.162, AMBER, 'vorbei')]):
    n = m.hypot(dx, dy); dx, dy = dx / n, dy / n
    t, pts = 0.0, []
    for _ in range(40):
        x, y = eye[0] + dx * t, eye[1] + dy * t
        d = dist2(x, y)
        pts.append((x, y, d))
        if d < 0.01 or x > 8.8:
            break
        t += d
    group = ['<g clip-path="url(#frame)">']
    for x, y, d in pts[:-1]:
        group.append(circle(P(x, y), d * S, colour, width=1.2, dash='4 4'))
    group.append('</g>')
    el += group
    end = pts[-1]
    el.append(line(P(*eye), P(end[0], end[1]), colour, 2))
    if k == 1:
        el.append(arrow_head(P(*eye), P(end[0], end[1]), colour))
    for x, y, d in pts[:-1]:
        el.append(dot(P(x, y), colour, 3.5))
    if k == 0:
        el.append(dot(P(end[0], end[1]), colour, 5))
        el.append(text(P(end[0], end[1])[0] - 72, P(end[0], end[1])[1] + 30, label, color=colour, weight='600'))
    else:
        xu = 8.3                                # the label above the ray, inside the frame
        el.append(text(P(xu, 0)[0], P(xu, eye[1] + (xu - eye[0]) * dy / dx)[1] - 14, label, color=colour, weight='600', anchor='end'))
el.append(dot(P(*eye), TEXT, 6))
el.append(text(P(*eye)[0] + 2, P(*eye)[1] - 14, 'Auge', color=TEXT))
save('strahl.svg', 480, 250, el)


# --- torus.svg ---------------------------------------------------------------
S, CX, CY = 80, 210, 170                    # the y-axis at CX, the centre at CY
P = lambda x, y: (CX + x * S, CY - y * S)
big, small = 1.4, 0.45
el = []
el.append(line(P(0, -0.9), P(0, 1.6), NOTE, 1.5, '6 5'))
el.append(text(P(0, 1.6)[0] + 8, P(0, 1.6)[1] + 4, 'y-Achse', color=NOTE, size=14))
el.append(line(P(-2.5, 0), P(2.6, 0), LINE, 1.5))
for s in (-1, 1):
    el.append(circle(P(s * big, 0), small * S, BLUE, fill='rgb(219,231,250)', width=2.5))
    el.append(dot(P(s * big, 0), BLUE, 3))
p = (2.3, 1.2)
ring = p[0] - big
foot = (big, 0)
el.append(line(P(*foot), P(p[0], 0), GREEN, 2.5))
el.append(line(P(p[0], 0), P(*p), GREEN, 2.5))
d = m.hypot(ring, p[1])
on = (big + ring / d * small, p[1] / d * small)
el.append(line(P(*on), P(*p), AMBER, 3))
el.append(line(P(*foot), P(*on), BLUE, 1.5, '3 3'))
el.append(dot(P(*p), AMBER, 6))
el.append(math('p', P(*p)[0] + 10, P(*p)[1] - 6, color=AMBER))
el.append(code('ring', (P(big, 0)[0] + P(p[0], 0)[0]) / 2, P(0, 0)[1] + 22, size=14, anchor='middle'))
el.append(code('q[1]', P(p[0], 0)[0] + 12, (P(0, 0)[1] + P(*p)[1]) / 2 + 5, size=14))
el.append(line(P(0, -0.75), P(big, -0.75), NOTE, 1.2))
for x in (0, big):
    el.append(line(P(x, -0.68), P(x, -0.82), NOTE, 1.2))
el.append(code('big', P(big / 2, 0)[0], P(0, -0.75)[1] + 22, size=14, anchor='middle'))
el.append(code('small', P(big, 0)[0] - 4, P(big, 0)[1] - 18, size=14, anchor='end'))
el.append(text(P(-2.5, 0)[0], 26, 'Querschnitt durch den Torus', color=NOTE, size=14))
save('torus.svg', 480, 300, el)


# --- mengen.svg --------------------------------------------------------------
el = ['<defs>']
panels = []
for k in range(3):
    ox = 10 + k * 160
    a, b = (ox + 60, 85), (ox + 98, 85)
    el.append(f'<clipPath id="ca{k}"><circle cx="{a[0]}" cy="{a[1]}" r="45"/></clipPath>')
    el.append(f'<mask id="mb{k}"><rect x="{ox}" y="0" width="160" height="200" fill="white"/><circle cx="{b[0]}" cy="{b[1]}" r="45" fill="black"/></mask>')
    panels.append((ox, a, b))
el.append('</defs>')
FILL = 'rgb(130,170,235)'
for k, (ox, a, b) in enumerate(panels):
    if k == 0:
        el.append(circle(a, 45, 'none', FILL, 0)); el.append(circle(b, 45, 'none', FILL, 0))
    elif k == 1:
        el.append(f'<circle cx="{b[0]}" cy="{b[1]}" r="45" fill="{FILL}" clip-path="url(#ca{k})"/>')
    else:
        el.append(f'<circle cx="{a[0]}" cy="{a[1]}" r="45" fill="{FILL}" mask="url(#mb{k})"/>')
    el.append(circle(a, 45, TEXT, width=1.5)); el.append(circle(b, 45, TEXT, width=1.5, dash='5 4'))
    el.append(math('A', a[0] - 30, a[1] + 6)); el.append(math('B', b[0] + 20, b[1] + 6))
    el.append(code(['union', 'intersection', 'difference'][k], ox + 79, 162, size=16, anchor='middle'))
    el.append(text(ox + 79, 188, ['min(a, b)', 'max(a, b)', 'max(a, −b)'][k], color=NOTE, size=16, anchor='middle'))
save('mengen.svg', 490, 202, el)
