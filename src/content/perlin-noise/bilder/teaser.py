#!/usr/bin/env python3
"""The card of »Marmor, Wolken und Feuer«: marble, clouds and corona side by
side, 1600 x 900, computed by the formulas of stufen/textures.py (the same
lattice table, fade, noise, turbulence and colours), vectorised with numpy.

    src/content/perlin-noise/bilder/teaser.py

writes bilder/teaser-base.webp; then src/scripts/journal-club/paper-on-teaser.py lays the top of the
paper's first page on it and writes teaser.webp.
"""
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, '..', '..', '..', '..'))
sys.path.insert(0, os.path.join(REPO, 'src', 'scripts'))
import drawings_container  # noqa: E402
drawings_container.ensure()

import numpy as np  # noqa: E402
from PIL import Image  # noqa: E402

sys.path.insert(0, os.path.join(os.path.dirname(HERE), 'stufen'))
import textures as t  # noqa: E402

PERM = np.array(t.PERM)
TABLE = np.array(t.TABLE, dtype=float)
W, H, GAP = 1600, 900, 10
PANEL = (W - 2 * GAP) // 3


def lattice(ix, iy):
    g = TABLE[PERM[(PERM[ix & 255] + iy) & 255]]
    return g[..., 0] / 128, g[..., 1] / 128, g[..., 2] / 256


def noise(x, y):
    ix, iy = np.floor(x).astype(int), np.floor(y).astype(int)
    u, v = t.fade(x - ix), t.fade(y - iy)
    def corner(cx, cy):
        a, b, d = lattice(cx, cy)
        return a * (x - cx) + b * (y - cy) + d
    bottom = corner(ix, iy) + (corner(ix + 1, iy) - corner(ix, iy)) * u
    top = corner(ix, iy + 1) + (corner(ix + 1, iy + 1) - corner(ix, iy + 1)) * u
    return bottom + (top - bottom) * v


def turbulence(x, y, pixel):
    total, scale = np.zeros_like(x), 1.0
    while scale > pixel:
        total += np.abs(noise(x / scale, y / scale) * scale)
        scale /= 2
    return total


def spline(tt, colors):
    colors = np.array(colors, dtype=float)
    tt = np.clip(tt, 0, 1) * (len(colors) - 1)
    i = np.minimum(np.floor(tt).astype(int), len(colors) - 2)
    f = (tt - i)[..., None]
    return colors[i] + (colors[i + 1] - colors[i]) * f


# each panel shows 3 units across, 900 pixels high: pixel = 3 / PANEL
pixel = 3.4 / PANEL
py, px = np.mgrid[0:H, 0:PANEL].astype(float)
x, y = px * pixel, py * pixel
marble = spline(0.5 + 0.5 * np.sin(3 * (x + 0.4 + turbulence(x + 0.4, y, pixel))), t.MARBLE)
clouds = spline(turbulence((x + 1.5) / 2, (y + 0.5) / 2, pixel), t.SKY)
# the corona zoomed out, so that it stays inside its panel
cpix = 5.2 / PANEL
cx, cy = px * cpix - 2.6, py * cpix - H * cpix / 2
radius = np.hypot(cx, cy)
corona = spline((radius - 1 + turbulence(cx, cy, cpix)) / 1.8, t.CORONA)
card = np.full((H, W, 3), 255.0)
for k, panel in enumerate([marble, clouds, corona]):
    card[:, k * (PANEL + GAP):k * (PANEL + GAP) + PANEL] = panel
Image.fromarray(np.clip(card + 0.5, 0, 255).astype(np.uint8)).save(os.path.join(HERE, 'teaser-base.webp'), quality=90)
