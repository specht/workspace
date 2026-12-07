#!/usr/bin/env python3
"""The two photos of »Median Cut und Dithering«, from Wikimedia Commons:

- street.png: »Colorful neon street signs in Kabukichō, Shinjuku, Tokyo«,
  Basile Morin, 2019, CC BY-SA 4.0. Hundreds of small, bright signs on a
  dark street: the Popularity Algorithm loses them all.
- aurora.png: »Aurora and perseids«, Stephan Sprinz, 2024, CC BY 4.0, the
  beach of Norderney. Smooth gradients of violet and green: 16 colours show
  steps, dithering smooths them.

    src/content/median-cut-dithering/bilder/photo.py

scales the originals beside this script (2000 pixels wide) to 1000 pixels
and writes them as PNG into src/static/median-cut-dithering (lossless, so
that the colours students count are the ones in the file). The scaled
pictures keep the licences of the originals; the page and index.html name
the authors.
"""

import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, '..', '..', '..', '..'))
sys.path.insert(0, os.path.join(REPO, 'src', 'scripts'))
import drawings_container  # noqa: E402
drawings_container.ensure()

from PIL import Image  # noqa: E402

for source, target in [('kabukicho-2019.jpg', 'street.png'), ('aurora-norderney-2024.jpg', 'aurora.png')]:
    photo = Image.open(os.path.join(HERE, source)).convert('RGB')
    photo = photo.resize((1000, round(photo.height * 1000 / photo.width)), Image.LANCZOS)
    photo.save(os.path.join(REPO, 'src/static/median-cut-dithering', target), optimize=True)
