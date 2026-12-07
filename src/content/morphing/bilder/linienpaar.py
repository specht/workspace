#!/usr/bin/env python3
"""Figure 1 of Beier and Neely redrawn: one pair of lines. Left the image
that is made, with the line PQ, the pixel X, u along the line and v
across it; right the source image with the line P'Q' and the point X' with
the same u and v.

    src/content/morphing/bilder/linienpaar.py

writes linienpaar-wide.svg (side by side, for the desktop) and
linienpaar.svg (one above the other, for narrow screens) into the
activity's folder; then
src/scripts/render-svg.rb embeds the fonts and writes the dark version.
"""
import math as m
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, '..', '..', '..', 'scripts'))
from diagram_labels import math, right_angle  # noqa: E402

TEXT, NOTE, BLUE, GREEN, AMBER, LINE = '#1f2937', '#6b7280', '#2b5fb4', '#16a34a', '#d97706', '#d1d5db'
W, H = 720, 330


def arrow(x1, y1, x2, y2, color, width=3):
    a = m.atan2(y2 - y1, x2 - x1)
    hx, hy = x2 - 13 * m.cos(a), y2 - 13 * m.sin(a)
    left = (hx + 6 * m.sin(a), hy - 6 * m.cos(a))
    right = (hx - 6 * m.sin(a), hy + 6 * m.cos(a))
    return (f'<line x1="{x1:.1f}" y1="{y1:.1f}" x2="{hx:.1f}" y2="{hy:.1f}" stroke="{color}" stroke-width="{width}"/>'
            f'<polygon points="{x2:.1f},{y2:.1f} {left[0]:.1f},{left[1]:.1f} {right[0]:.1f},{right[1]:.1f}" fill="{color}"/>')


def panel(ox, p, q, u, v, names, title):
    """p, q in panel coordinates; the point at u, v; names: P, Q, X labels (LaTeX)"""
    el = []
    d = (q[0] - p[0], q[1] - p[1])
    length = m.hypot(*d)
    n = (-d[1] / length, d[0] / length)            # perpendicular, as in the paper (y down)
    foot = (p[0] + u * d[0], p[1] + u * d[1])
    x = (foot[0] + v * n[0], foot[1] + v * n[1])
    P = (ox + p[0], p[1]); Q = (ox + q[0], q[1]); F = (ox + foot[0], foot[1]); X = (ox + x[0], x[1])
    el.append(f'<text x="{ox + 170}" y="34" text-anchor="middle" font-size="15" font-weight="600" fill="{TEXT}">{title}</text>')
    # u: along the line from P to the foot, drawn beside the line
    off = (-n[0] * 16, -n[1] * 16)
    el.append(f'<line x1="{P[0] + off[0]:.1f}" y1="{P[1] + off[1]:.1f}" x2="{F[0] + off[0]:.1f}" y2="{F[1] + off[1]:.1f}" stroke="{GREEN}" stroke-width="2"/>')
    for c in (P, F):
        el.append(f'<line x1="{c[0] + off[0] * 0.6:.1f}" y1="{c[1] + off[1] * 0.6:.1f}" x2="{c[0] + off[0] * 1.4:.1f}" y2="{c[1] + off[1] * 1.4:.1f}" stroke="{GREEN}" stroke-width="2"/>')
    mid = ((P[0] + F[0]) / 2 + off[0] * 2.1, (P[1] + F[1]) / 2 + off[1] * 2.1)
    el.append(math('u', mid[0] - 5, mid[1] + 6, color=GREEN))
    el.append(arrow(P[0], P[1], Q[0], Q[1], BLUE))
    # v: from the foot to X, dashed, with a right angle
    el.append(f'<line x1="{F[0]:.1f}" y1="{F[1]:.1f}" x2="{X[0]:.1f}" y2="{X[1]:.1f}" stroke="{GREEN}" stroke-width="2" stroke-dasharray="6 4"/>')
    el.append(right_angle(F[0], F[1], d[0] / length, d[1] / length, n[0], n[1], color=GREEN))
    vm = ((F[0] + X[0]) / 2 + d[0] / length * 14, (F[1] + X[1]) / 2 + d[1] / length * 14)
    el.append(math('v', vm[0] - 4, vm[1] + 6, color=GREEN))
    el.append(f'<circle cx="{P[0]:.1f}" cy="{P[1]:.1f}" r="5" fill="{BLUE}"/>')
    el.append(f'<circle cx="{X[0]:.1f}" cy="{X[1]:.1f}" r="7" fill="{AMBER}"/>')
    el.append(math(names[0], P[0] - 28, P[1] + 6, color=BLUE))
    el.append(math(names[1], Q[0] + 10, Q[1] + 6, color=BLUE))
    el.append(math(names[2], X[0] + 12, X[1] + 6, color=AMBER))
    return el


left = panel(10, (60, 250), (300, 220), 0.62, -95, ('P', 'Q', 'X'), 'Das Bild, das entsteht')
right = panel(370, (110, 290), (250, 90), 0.62, -95, ("P'", "Q'", "X'"), 'Das Quellbild')


def save(name, w, h, el):
    svg = (f'<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="0 0 {w} {h}" width="{w}" height="{h}" '
           f'font-family="IBM Plex Sans, DejaVu Sans, sans-serif">\n' + '\n'.join(el) + '\n</svg>\n')
    open(os.path.join(os.path.dirname(HERE), name), 'w').write(svg)


# the desktop: side by side
save('linienpaar-wide.svg', W, H, left + [f'<line x1="{W / 2}" y1="20" x2="{W / 2}" y2="{H - 10}" stroke="{LINE}" stroke-width="1.5"/>'] + right)
# narrow screens: one above the other
save('linienpaar.svg', 360, 2 * H, left + [f'<line x1="10" y1="{H}" x2="350" y2="{H}" stroke="{LINE}" stroke-width="1.5"/>',
                                            f'<g transform="translate(-360, {H})">'] + right + ['</g>'])
