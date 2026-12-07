#!/usr/bin/env python3
"""Pictures of results for »Perlin Noise«, by the formulas of
stufen/textures.py (vectorised as in teaser.py): noise, noise mixed in a
straight line (fade(t) = t, as students first write it), fractal and boring
marble over x and y from 0 to 6, 400 x 400, as WebP.

    src/content/perlin-noise/bilder/ergebnisse.py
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

PERM, TABLE = np.array(t.PERM), np.array(t.TABLE, dtype=float)


def noise(x, y, fade=t.fade):
    ix, iy = np.floor(x).astype(int), np.floor(y).astype(int)
    u, v = fade(x - ix), fade(y - iy)
    def corner(cx, cy):
        g = TABLE[PERM[(PERM[cx & 255] + cy) & 255]]
        return g[..., 0] / 128 * (x - cx) + g[..., 1] / 128 * (y - cy) + g[..., 2] / 256
    bottom = corner(ix, iy) + (corner(ix + 1, iy) - corner(ix, iy)) * u
    top = corner(ix, iy + 1) + (corner(ix + 1, iy + 1) - corner(ix, iy + 1)) * u
    return bottom + (top - bottom) * v


N = 400
py, px = np.mgrid[0:N, 0:N].astype(float)
x, y = px * 6 / N, py * 6 / N
gray = lambda v: np.repeat(np.clip(v * 255, 0, 255)[..., None], 3, axis=2)
fractal = sum(noise(x * 2 ** i, y * 2 ** i) / 2 ** i for i in range(6))
colors = np.array(t.MARBLE, dtype=float)
tt = np.clip(0.5 + 0.5 * np.sin(3 * x), 0, 1) * (len(colors) - 1)
i = np.minimum(np.floor(tt).astype(int), len(colors) - 2)
boring = colors[i] + (colors[i + 1] - colors[i]) * (tt - i)[..., None]
for name, arr in [('noise', gray(0.5 + 0.5 * noise(x, y))), ('noise-linear', gray(0.5 + 0.5 * noise(x, y, fade=lambda v: v))), ('fractal', gray(0.5 + 0.5 * fractal)), ('boring-marble', boring)]:
    Image.fromarray((arr + 0.5).astype(np.uint8)).save(os.path.join(os.path.dirname(HERE), name + '.webp'), quality=90)
