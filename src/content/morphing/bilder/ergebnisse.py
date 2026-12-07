#!/usr/bin/env python3
"""The warped face of »Ein Gesicht wird ein anderes«: the girl (portrait-01)
warped onto the lines of the old woman (portrait-05) at t = 1, 480 x 480
pixels, as verbogen.webp. Gleichungen (1) to (4) and the pseudocode for many
lines as in stufen/morph.py, with numpy for all pixels at once; a few pixels
are compared with warp_point of stufen/morph.py.

    src/content/morphing/bilder/ergebnisse.py
"""
import json
import os
import sys
import numpy as np
from PIL import Image

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, '..', '..', '..', '..'))
sys.path.insert(0, os.path.join(HERE, '..', 'stufen'))
from morph import warp_point  # noqa: E402

SIZE, A, B, P = 480, 1.0, 2.0, 0.5
spec = json.load(open(os.path.join(REPO, 'src/scripts/journal-club/morph-lines.json')))
f = SIZE / 1254
lines = lambda key: np.array([[[p[key][0] * f, p[key][1] * f], [p[key][2] * f, p[key][3] * f]] for p in spec['pairs']])
la, lb = lines('a'), lines('b')
face = lambda name: np.asarray(Image.open(os.path.join(REPO, 'src/static/journal-club/portraits', name + '.jpg')).convert('RGB').resize((SIZE, SIZE), Image.LANCZOS))


def warp(xy, dst, src):
    """xy: N x 2 pixels; returns N x 2 points X' in the source image"""
    dsum = np.zeros_like(xy); wsum = np.zeros(len(xy))
    for (pd, qd), (ps, qs) in zip(dst, src):
        d = qd - pd; perp = np.array([-d[1], d[0]]); rel = xy - pd
        u = rel @ d / (d @ d); v = rel @ perp / np.linalg.norm(d)
        d2 = qs - ps; perp2 = np.array([-d2[1], d2[0]])
        xs = ps + u[:, None] * d2 + (v / np.linalg.norm(d2))[:, None] * perp2
        dist = np.where(u < 0, np.linalg.norm(xy - pd, axis=1), np.where(u > 1, np.linalg.norm(xy - qd, axis=1), np.abs(v)))
        w = (np.linalg.norm(d) ** P / (A + dist)) ** B
        dsum += (xs - xy) * w[:, None]; wsum += w
    return xy + dsum / wsum[:, None]


ys, xs = np.mgrid[0:SIZE, 0:SIZE]
xy = np.stack([xs.ravel(), ys.ravel()], axis=1).astype(float)
pts = warp(xy, lb, la)
for k in (0, 12345, 100000, SIZE * SIZE - 1):
    ref = warp_point(xy[k].tolist(), lb.tolist(), la.tolist(), A, B, P)
    assert np.allclose(ref, pts[k]), (k, ref, pts[k])
img = face('portrait-01')
ix = np.clip(np.rint(pts[:, 0]), 0, SIZE - 1).astype(int); iy = np.clip(np.rint(pts[:, 1]), 0, SIZE - 1).astype(int)
Image.fromarray(img[iy, ix].reshape(SIZE, SIZE, 3)).save(os.path.join(os.path.dirname(HERE), 'verbogen.webp'), quality=88)
for name, out in [('portrait-01', 'face-a.webp'), ('portrait-05', 'face-b.webp')]:
    Image.fromarray(face(name)).save(os.path.join(os.path.dirname(HERE), out), quality=88)
print('verbogen.webp, face-a.webp, face-b.webp')
