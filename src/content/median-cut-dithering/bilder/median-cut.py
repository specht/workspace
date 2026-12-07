#!/usr/bin/env python3
"""Median cut drawn: 600 colours of the street photo as points, red to
the right and green upwards, in boxes after 0, 1 and 2 rounds of cutting.
Only two of the three numbers, so that the boxes do not overlap; the page
says so.

    src/content/median-cut-dithering/bilder/median-cut.py

writes median-cut-1.svg to median-cut-3.svg into the activity's folder; then
src/scripts/render-svg.rb embeds the fonts and writes the dark versions.
The points and the averages carry the colours of the photo, written as
rgb(…): they are the content of the drawing and stay the same in both
modes, which render-svg.rb leaves alone (it maps only #rrggbb).
"""

import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, '..', '..', '..', '..'))
sys.path.insert(0, os.path.join(REPO, 'src', 'scripts'))
import drawings_container  # noqa: E402
drawings_container.ensure()

from PIL import Image  # noqa: E402

OUT = os.path.dirname(HERE)
TEXT, NOTE, LINE = '#1f2937', '#6b7280', '#d1d5db'
# a halo around every point, the same in both modes (render-svg.rb keeps
# them): white, with a thin grey rim, so that dark points show on the dark
# page and light points on the white one
HALO, RIM = '#fdfdfd', '#9aa3ae'
W, H = 300, 330
X0, Y0, S = 44, 14, 236      # the plot: from (X0, Y0) to (X0 + S, Y0 + S)

photo = Image.open(os.path.join(REPO, 'src/static/median-cut-dithering/street.png')).convert('RGB')
data = list(photo.getdata())
points = data[::len(data) // 600][:600]


def px(c):
    return X0 + c[0] / 255 * S, Y0 + S - c[1] / 255 * S


def split(box):
    # the longer of the two sides, red or green; sorted, halved at the median
    side = 0 if (max(p[0] for p in box) - min(p[0] for p in box)) >= (max(p[1] for p in box) - min(p[1] for p in box)) else 1
    s = sorted(box, key=lambda p: p[side])
    return s[:len(s) // 2], s[len(s) // 2:]


def boxes_after(rounds):
    boxes = [points]
    for _ in range(rounds):
        boxes = [half for b in boxes for half in split(b)]
    return boxes


def average(box):
    return tuple(round(sum(p[c] for p in box) / len(box)) for c in range(3))


def drawing(rounds):
    boxes = boxes_after(rounds)
    el = []
    # axes
    el.append(f'<line x1="{X0}" y1="{Y0 + S}" x2="{X0 + S}" y2="{Y0 + S}" stroke="{LINE}" stroke-width="1.2"/>')
    el.append(f'<line x1="{X0}" y1="{Y0}" x2="{X0}" y2="{Y0 + S}" stroke="{LINE}" stroke-width="1.2"/>')
    el.append(f'<text x="{X0 + S / 2}" y="{Y0 + S + 22}" text-anchor="middle" font-size="14" fill="{NOTE}">Rot →</text>')
    el.append(f'<text x="{X0 - 14}" y="{Y0 + S / 2}" text-anchor="middle" font-size="14" fill="{NOTE}" transform="rotate(-90 {X0 - 14} {Y0 + S / 2})">Grün →</text>')
    for c in points:
        x, y = px(c)
        el.append(f'<circle cx="{x:.1f}" cy="{y:.1f}" r="3.9" fill="{RIM}"/>')
    for c in points:
        x, y = px(c)
        el.append(f'<circle cx="{x:.1f}" cy="{y:.1f}" r="3.3" fill="{HALO}"/>')
    for c in points:
        x, y = px(c)
        el.append(f'<circle cx="{x:.1f}" cy="{y:.1f}" r="2.4" fill="rgb({c[0]},{c[1]},{c[2]})"/>')
    for b in boxes:
        x1, y1 = px((min(p[0] for p in b), max(p[1] for p in b), 0))
        x2, y2 = px((max(p[0] for p in b), min(p[1] for p in b), 0))
        el.append(f'<rect x="{x1 - 1:.1f}" y="{y1 - 1:.1f}" width="{x2 - x1 + 2:.1f}" height="{y2 - y1 + 2:.1f}" fill="none" stroke="{TEXT}" stroke-width="1.6"/>')
    for b in boxes:
        a = average(b)
        x, y = px(a)
        el.append(f'<circle cx="{x:.1f}" cy="{y:.1f}" r="11.5" fill="{HALO}" stroke="{TEXT}" stroke-width="1.6"/>')
        el.append(f'<circle cx="{x:.1f}" cy="{y:.1f}" r="8" fill="rgb({a[0]},{a[1]},{a[2]})"/>')
    label = {0: '1 Box', 1: '2 Boxen', 2: '4 Boxen'}[rounds]
    el.append(f'<text x="{W / 2}" y="{H - 8}" text-anchor="middle" font-size="15" font-weight="600" fill="{TEXT}">{label}</text>')
    return (f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" width="{W}" height="{H}" '
            f'font-family="IBM Plex Sans, DejaVu Sans, sans-serif">\n' + '\n'.join(el) + '\n</svg>\n')


for k in range(3):
    with open(os.path.join(OUT, f'median-cut-{k + 1}.svg'), 'w') as f:
        f.write(drawing(k))
