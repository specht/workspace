#!/usr/bin/env python3
"""The three rules of Reynolds drawn: one boid (amber) among its neighbours
(blue), the circle of its neighbourhood, and the wish of the rule as a green
arrow.

- regel-abstand.svg: away from the neighbours, the nearest pushing hardest
- regel-gleichschritt.svg: towards the average velocity of the neighbours
- regel-mitte.svg: towards the centre of the neighbours

    src/content/boids/bilder/zeichnungen.py
"""
import math as m
import os

OUT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
TEXT, NOTE, BLUE, GREEN, AMBER, LINE = '#1f2937', '#6b7280', '#2b5fb4', '#16a34a', '#d97706', '#d1d5db'
W, H = 300, 300
C = (150, 150)
NB = [((210, 68), (1.0, -0.2)), ((150, 80), (0.9, -0.5)), ((242, 168), (1.0, 0.1)), ((105, 192), (1.0, -0.3)), ((200, 222), (0.8, -0.4))]
ME = (C, (0.15, 1.0))


def arrow(x1, y1, x2, y2, color, width=3):
    a = m.atan2(y2 - y1, x2 - x1)
    hx, hy = x2 - 12 * m.cos(a), y2 - 12 * m.sin(a)
    l = (hx + 6 * m.sin(a), hy - 6 * m.cos(a)); r = (hx - 6 * m.sin(a), hy + 6 * m.cos(a))
    return (f'<line x1="{x1:.1f}" y1="{y1:.1f}" x2="{hx:.1f}" y2="{hy:.1f}" stroke="{color}" stroke-width="{width}"/>'
            f'<polygon points="{x2:.1f},{y2:.1f} {l[0]:.1f},{l[1]:.1f} {r[0]:.1f},{r[1]:.1f}" fill="{color}"/>')


def boid(p, v, color, size=13):
    a = m.atan2(v[1], v[0]); c, s = m.cos(a), m.sin(a); x, y = p
    pts = [(x + c * size, y + s * size), (x - c * size * 0.6 - s * size * 0.55, y - s * size * 0.6 + c * size * 0.55),
           (x - c * size * 0.6 + s * size * 0.55, y - s * size * 0.6 - c * size * 0.55)]
    return f'<polygon points="{" ".join(f"{a:.1f},{b:.1f}" for a, b in pts)}" fill="{color}"/>'


def base(nb=None, heading=None):
    """heading: the way the amber boid faces (its own velocity unless given)"""
    nb = nb or NB
    el = [f'<circle cx="{C[0]}" cy="{C[1]}" r="105" fill="none" stroke="{LINE}" stroke-width="1.5" stroke-dasharray="6 5"/>']
    for p, v in nb:
        el.append(boid(p, v, BLUE))
    # the amber boid comes last (save), above the arrows that start at its
    # centre, so that its point stays visible
    global HEADING
    HEADING = heading or ME[1]
    return el


def save(name, el, caption):
    el.append(boid(ME[0], HEADING, AMBER, 15))
    el.append(f'<text x="{W / 2}" y="{H - 8}" font-size="15" text-anchor="middle" fill="{TEXT}">{caption}</text>')
    open(os.path.join(OUT, name), 'w').write(
        f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" width="{W}" height="{H}" font-family="IBM Plex Sans, DejaVu Sans, sans-serif">\n'
        + '\n'.join(el) + '\n</svg>\n')


# separation: a push from each neighbour, 1/d^2, summed
push = [0.0, 0.0]
for p, _ in NB:
    dx, dy = C[0] - p[0], C[1] - p[1]; d = m.hypot(dx, dy)
    push[0] += dx / d ** 3; push[1] += dy / d ** 3
el = base(heading=push)
for p, _ in NB:
    el.append(f'<line x1="{p[0]}" y1="{p[1]}" x2="{C[0]}" y2="{C[1]}" stroke="{NOTE}" stroke-width="1" stroke-dasharray="3 3"/>')
k = 55 / m.hypot(*push)
el.append(arrow(C[0], C[1], C[0] + push[0] * k, C[1] + push[1] * k, GREEN))
save('regel-abstand.svg', el, 'weg von den Nachbarn')

# alignment: average velocity of the neighbours minus the own
el = base()
avg = [sum(v[0] for _, v in NB) / len(NB), sum(v[1] for _, v in NB) / len(NB)]
el.append(arrow(C[0], C[1], C[0] + ME[1][0] * 70, C[1] + ME[1][1] * 70, AMBER, 2))
el.append(arrow(C[0], C[1], C[0] + avg[0] * 70, C[1] + avg[1] * 70, BLUE, 2))
el.append(arrow(C[0] + ME[1][0] * 70, C[1] + ME[1][1] * 70, C[0] + avg[0] * 70, C[1] + avg[1] * 70, GREEN))
save('regel-gleichschritt.svg', el, 'so fliegen wie die Nachbarn')

# cohesion: towards the centre of the neighbours
SIDE = [((200, 72), (1.0, -0.2)), ((238, 122), (0.9, -0.5)), ((232, 190), (1.0, 0.1)), ((178, 112), (1.0, -0.3)), ((190, 172), (0.8, -0.4))]
cen = (sum(p[0] for p, _ in SIDE) / len(SIDE), sum(p[1] for p, _ in SIDE) / len(SIDE))
el = base(SIDE, heading=(cen[0] - C[0], cen[1] - C[1]))
for p, _ in SIDE:
    el.insert(1, f'<line x1="{p[0]}" y1="{p[1]}" x2="{cen[0]:.1f}" y2="{cen[1]:.1f}" stroke="{NOTE}" stroke-width="1" stroke-dasharray="3 3"/>')
el.append(f'<circle cx="{cen[0]:.1f}" cy="{cen[1]:.1f}" r="5" fill="none" stroke="{GREEN}" stroke-width="2"/>')
el.append(f'<line x1="{cen[0] - 7:.1f}" y1="{cen[1]:.1f}" x2="{cen[0] + 7:.1f}" y2="{cen[1]:.1f}" stroke="{GREEN}" stroke-width="2"/>')
el.append(f'<line x1="{cen[0]:.1f}" y1="{cen[1] - 7:.1f}" x2="{cen[0]:.1f}" y2="{cen[1] + 7:.1f}" stroke="{GREEN}" stroke-width="2"/>')
el.append(arrow(C[0], C[1], cen[0] + (C[0] - cen[0]) * 0.15, cen[1] + (C[1] - cen[1]) * 0.15, GREEN))
save('regel-mitte.svg', el, 'zur Mitte der Nachbarn')
