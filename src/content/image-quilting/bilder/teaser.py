#!/usr/bin/env python3
"""The card of »Image Quilting«: three bands, a brick wall, pebbles and
coffee beans. Each starts on the left with a piece of the photo (the sample)
and is continued to the right of a thin white line by quilting blocks from
that piece alone: the overlap error (with FFT for all blocks at once), a
random block within 1.1 times the best error, the minimum error boundary cut
on the left and on the top, as in Section 2.2 of the paper.

    src/content/image-quilting/bilder/teaser.py

writes teaser.webp (1600 x 900) into the activity's folder.
"""
import os
import numpy as np
from PIL import Image, ImageDraw

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(os.path.dirname(HERE), 'teaser.webp')
W, BAND, SW = 1600, 300, 440         # card width, band height, sample width
rng = np.random.default_rng(2001)


def min_cut(e):
    """Equation (1): for each row the column of the cheapest vertical path"""
    E = e.copy()
    for i in range(1, len(e)):
        left = np.r_[np.inf, E[i - 1, :-1]]
        right = np.r_[E[i - 1, 1:], np.inf]
        E[i] += np.minimum(np.minimum(left, E[i - 1]), right)
    path = [int(np.argmin(E[-1]))]
    for i in range(len(e) - 2, -1, -1):
        j = path[-1]
        lo, hi = max(0, j - 1), min(e.shape[1], j + 2)
        path.append(lo + int(np.argmin(E[i, lo:hi])))
    return path[::-1]


def errors(tex, O, w):
    """Σ w · (block − O)² for every block of tex, by FFT"""
    H, Wt = tex.shape[:2]
    b = O.shape[0]

    def k(a):
        p = np.zeros((H, Wt)); p[:b, :b] = a
        return np.conj(np.fft.rfft2(p))
    s = np.fft.rfft2((tex ** 2).sum(2)) * k(w)
    for c in range(3):
        s -= 2 * np.fft.rfft2(tex[:, :, c]) * k(w * O[:, :, c])
    r = np.fft.irfft2(s, (H, Wt))[:H - b + 1, :Wt - b + 1] + (w[:, :, None] * O ** 2).sum()
    return np.maximum(r, 0)


def grow(sample, b, ov):
    step = b - ov
    out = np.zeros((BAND + b, W + b, 3))
    filled = np.zeros(out.shape[:2], bool)
    out[:BAND, :SW] = sample; filled[:BAND, :SW] = True
    for y in range(0, BAND, step):
        for x in range(SW - ov, W, step):
            O = out[y:y + b, x:x + b]; F = filled[y:y + b, x:x + b]
            err = errors(sample, O, F.astype(float))
            ys, xs = np.nonzero(err <= err.min() * 1.1 + 1e-9)
            k = rng.integers(len(ys))
            blk = sample[ys[k]:ys[k] + b, xs[k]:xs[k] + b]
            keep = np.ones((b, b), bool)
            d = ((blk - O) ** 2).sum(2)
            if F[:, 0].any():
                for i, j in enumerate(min_cut(d[:, :ov])):
                    keep[i, :j] = False
            if F[0, :].any():
                for j, i in enumerate(min_cut(d[:ov, :].T)):
                    keep[:i, j] = False
            keep |= ~F
            O[keep] = blk[keep]; F[:] = True
    return out[:BAND, :W]


def load(name, crop=None):
    im = Image.open(os.path.join(HERE, name)).convert('RGB')
    if crop:
        im = im.crop(crop)
    f = max(SW / im.width, BAND / im.height)
    im = im.resize((round(im.width * f), round(im.height * f)), Image.LANCZOS)
    return np.asarray(im, float)[:BAND, :SW] / 255


bands = [(load('bricks-wall.jpg'), 56), (load('pebbles-rethymno.jpg'), 56),
         (load('coffee-beans.jpg', (0, 0, 1400, 955)), 48)]
card = np.zeros((BAND * 3, W, 3))
for i, (s, b) in enumerate(bands):
    card[i * BAND:(i + 1) * BAND] = grow(s, b, b // 6)
    print('band', i, flush=True)
im = Image.fromarray((np.clip(card, 0, 1) * 255 + 0.5).astype(np.uint8))
ImageDraw.Draw(im).line([(SW, 0), (SW, 3 * BAND)], fill=(255, 255, 255), width=3)
im.save(OUT, quality=90)
print(OUT)
