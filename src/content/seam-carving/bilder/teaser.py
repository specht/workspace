#!/usr/bin/env python3
"""Writes the card of »Seam Carving« (teaser.webp, 1600 × 900): on the left
the lighthouse (the photo cut from 24 % to 95.5 % of its width, 960 × 900)
with the first 80 of 330 seams in red, on the right the photo after all 330,
630 pixels wide. The seams use forward energy, the rules of stufen/seam.py
(costs, cumulative_forward, seam_forward) written with numpy, because pure
Python would take a quarter of an hour; on the small lighthouse both choose
the same seams (checked first).

    python3 src/content/seam-carving/bilder/teaser.py
"""
import os
import sys
import numpy as np
from PIL import Image

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), 'stufen'))
import seam as S  # noqa: E402
from fotos import lighthouse  # noqa: E402

RED = [225, 30, 30]
SEAMS, SHOWN = 330, 80


def seam_forward(img):
    h, w = img.shape[:2]
    pad = np.pad(img, ((1, 0), (1, 1), (0, 0)), mode='edge')    # a missing pixel is the pixel itself
    left, right, up = pad[1:, :-2], pad[1:, 2:], pad[:-1, 1:-1]
    cu = np.abs(right - left).sum(2)
    cl = cu + np.abs(up - left).sum(2)
    cr = cu + np.abs(up - right).sum(2)
    M = np.zeros((h, w))
    M[0] = cu[0]
    for i in range(1, h):
        ml = np.r_[np.inf, M[i - 1, :-1]] + cl[i]
        mu = M[i - 1] + cu[i]
        mr = np.r_[M[i - 1, 1:], np.inf] + cr[i]
        M[i] = np.minimum(np.minimum(ml, mu), mr)
    path = [int(np.argmin(M[-1]))]
    for i in range(h - 1, 0, -1):
        j = path[-1]
        options = [(M[i - 1, j] + cu[i, j], j)]
        if j > 0:
            options.append((M[i - 1, j - 1] + cl[i, j], j - 1))
        if j < w - 1:
            options.append((M[i - 1, j + 1] + cr[i, j], j + 1))
        path.append(min(options)[1])    # on a tie the left column
    return path[::-1]


def carve(img, k):
    h = img.shape[0]
    places = np.tile(np.arange(img.shape[1]), (h, 1))
    seams = []
    for _ in range(k):
        p = seam_forward(img)
        keep = np.ones(img.shape[:2], bool)
        keep[np.arange(h), p] = False
        seams.append(places[np.arange(h), p])
        img = img[keep].reshape(h, -1, 3)
        places = places[keep].reshape(h, -1)
    return img, seams


if __name__ == '__main__':
    small = lighthouse()
    rows = [[list(small.getpixel((x, y))) for x in range(small.width)] for y in range(small.height)]
    a = np.asarray(small, float)
    for _ in range(3):
        p = S.seam_forward(rows, S.cumulative_forward(rows))
        assert p == seam_forward(a), 'numpy and stufen/seam.py choose different seams'
        rows = S.remove_seam(rows, p)
        a = np.delete(a.reshape(-1, 3), [y * a.shape[1] + x for y, x in enumerate(p)], 0).reshape(a.shape[0], -1, 3)

    photo = Image.open(os.path.join(HERE, 'lighthouse-texel.jpg')).convert('RGB')
    w, h = photo.size
    crop = photo.crop((int(0.24 * w), 0, int(0.955 * w), h)).resize((960, 900), Image.LANCZOS)
    carved, seams = carve(np.asarray(crop, float), SEAMS)
    left = np.asarray(crop).copy()
    for p in seams[:SHOWN]:
        left[np.arange(900), p] = RED
    card = Image.new('RGB', (1600, 900), 'white')
    card.paste(Image.fromarray(left), (0, 0))
    card.paste(Image.fromarray(carved.astype(np.uint8)), (970, 0))
    card.save(os.path.join(HERE, '..', 'teaser.webp'), quality=80)
    print('teaser.webp', carved.shape[1])
