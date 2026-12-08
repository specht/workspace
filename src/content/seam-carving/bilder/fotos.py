#!/usr/bin/env python3
"""Writes the picture of »Seam Carving« (src/static/seam-carving/lighthouse.png)
from the photo in bilder/: the lighthouse of De Cocksdorp on Texel (Dietmar
Rabich, 2026, CC BY-SA 4.0), cut on the left before the radio mast and on the
right after the house, 256 × 200 pixels.

    python3 src/content/seam-carving/bilder/fotos.py
"""
import os
from PIL import Image

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(HERE, '..', '..', '..', 'static', 'seam-carving')
WIDTH, HEIGHT = 256, 200


def lighthouse():
    photo = Image.open(os.path.join(HERE, 'lighthouse-texel.jpg')).convert('RGB')
    w, h = photo.size
    return photo.crop((int(0.17 * w), 0, int(0.955 * w), h)).resize((WIDTH, HEIGHT), Image.LANCZOS)


if __name__ == '__main__':
    lighthouse().save(os.path.join(OUT, 'lighthouse.png'))
    print('lighthouse.png', WIDTH, HEIGHT)
