#!/usr/bin/env python3
"""The result pictures of »Image Quilting«, made with the solution in
stufen/quilting.py from the samples students get (src/static/image-quilting),
seed 1 as in run.py, enlarged three times without smoothing (two times for
the tiles):

- random.webp: Figure 2 (a) with the wall
- overlap.webp, cut.webp: Figure 2 (b) and (c) with the pebbles, where a
  straight edge through a stone shows best
- small-blocks.webp: the wall with blocks of 8 pixels
- tiles-quilt.webp, tiles-seamless.webp: a quilt and a seamless quilt of the
  wall, two by two
- seamless-coffee.webp: a seamless tile of the coffee beans, two by two

    src/content/image-quilting/bilder/ergebnisse.py
"""
import os
import sys
from PIL import Image

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.dirname(HERE)
STATIC = os.path.join(HERE, '..', '..', '..', 'static', 'image-quilting')
sys.path.insert(0, os.path.join(OUT, 'stufen'))
import quilting as Q  # noqa: E402

SIZES = {'bricks': 24, 'pebbles': 20, 'coffee': 16}


def sample(name):
    im = Image.open(os.path.join(STATIC, f'{name}.png')).convert('RGB')
    return [[list(im.getpixel((x, y))) for x in range(im.width)] for y in range(im.height)]


def picture(rows, copies=1):
    h, w = len(rows), len(rows[0])
    out = Image.new('RGB', (w * copies, h * copies))
    out.putdata([tuple(rows[y % h][x % w]) for y in range(h * copies) for x in range(w * copies)])
    return out


def save(im, name, scale):
    im.resize((im.width * scale, im.height * scale), Image.NEAREST).save(os.path.join(OUT, name), quality=92)
    print(name, im.width * scale, im.height * scale)


bricks = sample('bricks')
size = SIZES['bricks']
ov = max(2, size // 6)

Q.seed(1)
out = Q.blank(8 * size, 8 * size)
corners = Q.positions(bricks, size, 1)
for r in range(8):
    for c in range(8):
        p = Q.pick(corners)
        Q.paste(out, r * size, c * size, Q.block(bricks, p[0], p[1], size))
save(picture(out), 'random.webp', 3)

Q.seed(1)
save(picture(Q.quilt(bricks, 8, 2, 24, 24)), 'small-blocks.webp', 3)
Q.seed(1)
save(picture(Q.quilt(bricks, size, ov, 8, 8), 2), 'tiles-quilt.webp', 2)
Q.seed(1)
save(picture(Q.quilt_seamless(bricks, size, ov, 8, 8), 2), 'tiles-seamless.webp', 2)

# Figure 2 (b): quilt with whole blocks, the stage before the cut
pebbles = sample('pebbles')
cut_paste = Q.paste_cut
Q.paste_cut = lambda out, y, x, candidate, overlap: Q.paste(out, y, x, candidate)
Q.seed(1)
save(picture(Q.quilt(pebbles, 20, 3, 8, 8)), 'overlap.webp', 3)
Q.paste_cut = cut_paste
Q.seed(1)
save(picture(Q.quilt(pebbles, 20, 3, 8, 8)), 'cut.webp', 3)
Q.seed(1)
save(picture(Q.quilt_seamless(sample('coffee'), 16, 2, 8, 8), 2), 'seamless-coffee.webp', 2)
