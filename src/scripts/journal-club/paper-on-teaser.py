#!/usr/bin/env python3
"""The card picture of a Journal Club paper: its plain teaser
(bilder/teaser-base.webp, made by the activity's own teaser script) with the
top of the paper's first page lying on it, the original scan (bilder/
paper-top.png: title, authors, the journal's head line). Small and not meant
to be read; it makes the card recognisable as a paper.

    src/scripts/journal-club/paper-on-teaser.py color-quantization perlin-noise boids morphing

writes teaser.webp into each activity's folder. Where the sheet lies is set
below per activity: on a quiet part of the picture, clear of the sides,
which the cards in pairs crop by about a ninth together.
"""
import os
import sys
from PIL import Image, ImageFilter

REPO = os.path.abspath(os.path.join(os.path.dirname(__file__), '..', '..', '..'))
# width of the sheet, its centre in the 1600 × 900 teaser, the angle in degrees
PLACE = {
    'color-quantization': (660, (500, 740), -2.0),
    'perlin-noise': (660, (560, 745), 1.5),
    'boids': (660, (1130, 745), -1.5),
    'morphing': (660, (800, 745), 1.5),
}


def place(teaser, sheet, width, center, angle):
    sheet = sheet.convert('RGB').resize((width, round(sheet.height * width / sheet.width)), Image.LANCZOS).convert('RGBA')
    sheet = sheet.rotate(angle, resample=Image.BICUBIC, expand=True)
    mask = sheet.split()[3]
    base = teaser.convert('RGBA')
    x, y = round(center[0] - sheet.width / 2), round(center[1] - sheet.height / 2)
    # a soft shadow below and to the right, as of a sheet lying on the picture
    shadow = Image.new('RGBA', sheet.size, (0, 0, 0, 0))
    shadow.putalpha(mask.point(lambda a: a * 0.55).filter(ImageFilter.GaussianBlur(10)))
    base.alpha_composite(shadow, (x + 7, y + 11))
    base.alpha_composite(sheet, (x, y))
    return base.convert('RGB')


for slug in sys.argv[1:] or PLACE:
    folder = os.path.join(REPO, 'src', 'content', slug)
    teaser = Image.open(os.path.join(folder, 'bilder', 'teaser-base.webp'))
    sheet = Image.open(os.path.join(folder, 'bilder', 'paper-top.png'))
    width, center, angle = PLACE[slug]
    place(teaser, sheet, width, center, angle).save(os.path.join(folder, 'teaser.webp'), quality=90)
    print(slug)
