#!/usr/bin/env python3
"""Writes the small samples students quilt (src/static/image-quilting/
bricks.png, pebbles.png, coffee.png) from the photos in this folder.

    src/content/image-quilting/bilder/samples.py
"""
import os
from PIL import Image

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(HERE, '..', '..', '..', 'static', 'image-quilting')
for photo, name in [('bricks-wall.jpg', 'bricks'), ('pebbles-rethymno.jpg', 'pebbles'), ('coffee-beans.jpg', 'coffee')]:
    im = Image.open(os.path.join(HERE, photo)).convert('RGB')
    im = im.resize((120, round(im.height * 120 / im.width)), Image.LANCZOS)
    im.save(os.path.join(OUT, f'{name}.png'))
    print(name, im.size)
