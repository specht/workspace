#!/usr/bin/env python3
"""The card of »Ein Foto in 16 Farben«: a portrait, the left half as it is,
the right half in 16 colours (Heckbert's median cut, dithered with his three
weights and every value kept between 0 and 255), the palette as a strip.

    src/content/color-quantization/bilder/teaser.py [COLOURS]

writes teaser.webp into the activity's folder. The algorithms follow
stufen/quantize.js rule for rule (the box with the most colours is split,
at floor(n / 2) after a stable sort along the longest side; the average is
rounded), so that the card shows what students build.
"""

import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, '..', '..', '..', '..'))
sys.path.insert(0, os.path.join(REPO, 'src', 'scripts'))
import drawings_container  # noqa: E402
drawings_container.ensure()

import numpy as np  # noqa: E402
from PIL import Image, ImageDraw  # noqa: E402

K = int(sys.argv[1]) if len(sys.argv) > 1 else 16
W, H = 1600, 900


def longest_side(colors):
    return int(np.argmax(colors.max(axis=0) - colors.min(axis=0)))   # the first of equal ranges, as in JavaScript


def split(colors):
    c = longest_side(colors)
    order = np.argsort(colors[:, c], kind='stable')
    s = colors[order]
    half = len(s) // 2
    return s[:half], s[half:]


def js_round(x):
    return np.floor(x + 0.5)    # Math.round: halves go up


def median_cut(pixels, k):
    boxes = [pixels]
    while len(boxes) < k:
        i = max(range(len(boxes)), key=lambda j: (len(boxes[j]), -j))
        if len(boxes[i]) < 2:
            break
        a, b = split(boxes[i])
        boxes[i:i + 1] = [a, b]
    return np.array([js_round(b.mean(axis=0)) for b in boxes])


def dither(image, palette):
    work = image.astype(np.float64).copy()
    h, w, _ = work.shape
    out = np.zeros_like(work)
    for y in range(h):
        for x in range(w):
            d = ((palette - work[y, x]) ** 2).sum(axis=1)
            chosen = palette[int(np.argmin(d))]      # the first of equal distances, as nearest() keeps the first
            out[y, x] = chosen
            error = work[y, x] - chosen
            for dx, dy, share in ((1, 0, 3 / 8), (0, 1, 3 / 8), (1, 1, 1 / 4)):
                if x + dx < w and y + dy < h:
                    work[y + dy, x + dx] = np.clip(work[y + dy, x + dx] + error * share, 0, 255)
    return out.astype(np.uint8)


portrait = Image.open(os.path.join(REPO, 'src/static/journal-club/portraits/portrait-09.jpg')).convert('RGB')
# 16:9 close around the face, so that the grey background does not take half
# of the palette, then the size of the card
crop = portrait.crop((177, 330, 1077, 330 + round(900 * 9 / 16))).resize((W, H), Image.LANCZOS)
pixels = np.asarray(crop)
# the palette from the whole picture, computed on a quarter of the pixels (every second row and column)
palette = median_cut(pixels[::2, ::2].reshape(-1, 3).astype(np.int64), K)
# dithered at half size, then enlarged, so that the dots stay visible on the card
small = np.asarray(crop.resize((W // 2, H // 2), Image.LANCZOS))
quantized = Image.fromarray(dither(small, palette)).resize((W, H), Image.NEAREST)

card = crop.copy()
card.paste(quantized.crop((W // 2, 0, W, H)), (W // 2, 0))
d = ImageDraw.Draw(card)
d.line([(W // 2, 0), (W // 2, H)], fill=(255, 255, 255), width=4)
# the palette: K squares along the bottom of the right half
size, gap = 36, 6
order = sorted(range(len(palette)), key=lambda i: palette[i].sum())
x0 = W // 2 + (W // 2 - (len(order) * (size + gap) - gap)) // 2
for n, i in enumerate(order):
    x = x0 + n * (size + gap)
    d.rectangle([x - 2, H - 62, x + size + 1, H - 62 + size + 3], fill=(255, 255, 255))
    d.rectangle([x, H - 60, x + size - 1, H - 60 + size - 1], fill=tuple(int(v) for v in palette[i]))
card.save(os.path.join(os.path.dirname(HERE), 'teaser.webp'), quality=90)
