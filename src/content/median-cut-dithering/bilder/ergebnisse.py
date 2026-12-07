#!/usr/bin/env python3
"""Pictures of results for »Median Cut und Dithering«, computed by the rules of
stufen/quantize.js (vectorised): the street with eight fixed colours, with
the Popularity Algorithm and with median cut (16 colours each), the aurora
with median cut (16 colours, the bands) and with dithering. Each 600 pixels
wide, as WebP into the activity's folder.

    src/content/median-cut-dithering/bilder/ergebnisse.py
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

sys.path.insert(0, HERE)
from teaser import median_cut, dither  # noqa: E402  (teaser.py only draws when run itself)

OUT = os.path.dirname(HERE)
FIXED = np.array([[0, 0, 0], [255, 0, 0], [0, 255, 0], [0, 0, 255], [255, 255, 0], [255, 0, 255], [0, 255, 255], [255, 255, 255]])


def load(name):
    im = Image.open(os.path.join(REPO, 'src/static/median-cut-dithering', name)).convert('RGB')
    return np.asarray(im.resize((600, round(im.height * 600 / im.width)), Image.LANCZOS)).astype(np.int64)


def redraw(img, palette):
    flat = img.reshape(-1, 3)
    d = ((flat[:, None, :] - palette[None].astype(np.int64)) ** 2).sum(2)
    return palette[d.argmin(1)].reshape(img.shape).astype(np.uint8)


def popularity(img, k):
    c = img.reshape(-1, 3)
    c = c - c % 8
    keys, counts = np.unique(c, axis=0, return_counts=True)
    return keys[np.argsort(-counts, kind='stable')[:k]]


def save(arr, name):
    Image.fromarray(arr.astype(np.uint8)).save(os.path.join(OUT, name), quality=90)


street, aurora = load('street.png'), load('aurora.png')
save(redraw(street, FIXED), 'street-fixed.webp')
save(redraw(street, popularity(street, 16)), 'street-popularity.webp')
save(redraw(street, median_cut(street.reshape(-1, 3), 16)), 'street-median-cut.webp')
pal = median_cut(aurora.reshape(-1, 3), 16)
save(redraw(aurora, pal), 'aurora-median-cut.webp')
save(dither(aurora, pal), 'aurora-dither.webp')
