#!/usr/bin/env python3
"""The photo of »Ein Foto in 16 Farben«: the ten generated portraits of the
Journal Club (src/static/journal-club/portraits) side by side, 5 x 2, as one
picture of 800 x 400 pixels. The grey background takes most of it, the tops
in ten colours little: where the popularity algorithm fails.

    src/content/color-quantization/bilder/photo.py

writes src/static/color-quantization/photo.png (lossless, so that the
colours students count are the ones in the file).
"""

import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, '..', '..', '..', '..'))
sys.path.insert(0, os.path.join(REPO, 'src', 'scripts'))
import drawings_container  # noqa: E402
drawings_container.ensure()

from PIL import Image  # noqa: E402

CELL_W, CELL_H = 160, 200
sheet = Image.new('RGB', (5 * CELL_W, 2 * CELL_H))
for k in range(10):
    im = Image.open(os.path.join(REPO, 'src/static/journal-club/portraits', f'portrait-{k + 1:02d}.jpg')).convert('RGB')
    # head and shoulders, 4:5, the eyes a little above the middle
    face = im.crop((227, 120, 1027, 1120)).resize((CELL_W, CELL_H), Image.LANCZOS)
    sheet.paste(face, ((k % 5) * CELL_W, (k // 5) * CELL_H))
sheet.save(os.path.join(REPO, 'src/static/color-quantization/photo.png'), optimize=True)
