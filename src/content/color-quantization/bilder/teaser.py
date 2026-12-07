#!/usr/bin/env python3
"""The card of »Ein Foto in 16 Farben«: the street of the activity
(»Colorful neon street signs in Kabukichō, Shinjuku, Tokyo«, Basile Morin,
Wikimedia Commons, CC BY-SA 4.0), the left half as it is, the right half in
16 colours (Heckbert's median cut, dithered with his three weights and every
value kept between 0 and 255). No strip of the palette: in a night photo
half of it are dark tones that look alike on a card.

    src/content/color-quantization/bilder/teaser.py [COLOURS]

writes bilder/teaser-base.webp; then src/scripts/journal-club/paper-on-teaser.py lays the top of the
paper's first page on it and writes teaser.webp. The algorithms follow
stufen/quantize.js rule for rule (the box with the most colours is split,
at floor(n / 2) after a stable sort along the longest side; the average is
rounded), so that the card shows what students build. The card is an
adaptation of the photo and stays under CC BY-SA 4.0.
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


if __name__ == '__main__':
    photo = Image.open(os.path.join(HERE, 'kabukicho-2019.jpg')).convert('RGB')
    # 16:9 out of the 3:2 photo, a little more of the signs than of the street
    crop = photo.crop((0, 60, 2000, 60 + 1125)).resize((W, H), Image.LANCZOS)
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
    card.save(os.path.join(HERE, 'teaser-base.webp'), quality=90)
