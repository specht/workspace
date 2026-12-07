#!/usr/bin/env python3
"""The card of »Poisson Image Editing«: the glacier lake at sunset with the
same balloon twice, on the left pasted with the blue sky around it, on the
right cloned with Equation (10) by the solution (stufen/poisson.py). clone
works on a window around the balloon only: outside the mask nothing changes,
so the result is the same as for the whole photo.

    src/content/poisson-image-editing/bilder/teaser.py   (a minute or two)

writes teaser.webp (1600 x 900) into the activity's folder.
"""
import os
import sys
from PIL import Image

HERE = os.path.dirname(os.path.abspath(__file__))
DIR = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(DIR, 'stufen'))
import poisson as P  # noqa: E402

S = 250                                  # the balloon's square, in pixels


def rows(im):
    return [[list(im.getpixel((x, y))) for x in range(im.width)] for y in range(im.height)]


def mask(width, height, x, y):
    """the loose ellipse around the balloon in its square at (x, y)"""
    return P.ellipse(width, height, x + 0.5 * S, y + 0.515 * S, 0.4 * S, 0.455 * S)


lake = Image.open(os.path.join(HERE, 'lake-jokulsarlon.jpg')).convert('RGB').crop((0, 0, 1600, 900))
balloon = Image.open(os.path.join(HERE, 'balloon-moon.jpg')).convert('RGB')
square = balloon.crop((170, 340, 1010, 1180)).resize((S, S), Image.LANCZOS)

# left: pasted, the ellipse with its blue sky
m = mask(S, S, 0, 0)
B = rows(square)
left = lake.copy()
for y in range(S):
    for x in range(S):
        if m[y][x]:
            left.putpixel((170 + x, 60 + y), tuple(B[y][x]))

# right: cloned in a window with a margin of 4 pixels around the square
X, Y, G = 1160, 50, 4
window = (X - G, Y - G, X + S + G, Y + S + G)
dest = rows(lake.crop(window))
src = [row[:] for row in dest]
for y in range(S):
    for x in range(S):
        src[G + y][G + x] = B[y][x]
result = P.clone(dest, src, mask(S + 2 * G, S + 2 * G, G, G))
patch = Image.new('RGB', (S + 2 * G, S + 2 * G))
patch.putdata([tuple(c) for r in result for c in r])
left.paste(patch, window[:2])
left.save(os.path.join(DIR, 'teaser.webp'), quality=88)
print(os.path.join(DIR, 'teaser.webp'))
