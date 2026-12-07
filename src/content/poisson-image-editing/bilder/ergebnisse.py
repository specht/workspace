#!/usr/bin/env python3
"""The pictures of results on the page, made with the solution
(stufen/poisson.py) from the same photos and masks as run.py, but at twice
the size, so that they are sharp on the page:

- moon-before.webp, moon-after.webp: the moon filled with the membrane
- floe-*.webp: the ice floe, its place filled with the membrane and with
  water from beside it (cut out and enlarged)
- balloon-paste.webp, balloon-clone.webp: the sky with the balloon (cut out)
- text-clone.webp, text-mixed.webp: the word on the wall, cloned and mixed
- phone-box.webp: grey but for the phone box
- balloon-red.webp: grey but for the balloon, which turns red
- coffee-repeat.webp, coffee-tile.webp: the coffee beans two by two, as they
  are and made tileable

    src/content/poisson-image-editing/bilder/ergebnisse.py   (some minutes)
"""
import os
import sys
from PIL import Image

HERE = os.path.dirname(os.path.abspath(__file__))
DIR = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(DIR, 'stufen'))
sys.path.insert(0, HERE)
import poisson as P  # noqa: E402
from fotos import cover, coffee, text_picture  # noqa: E402

K = 2   # twice the size of the pictures in the Workspace


def rows(im):
    return [[list(im.getpixel((x, y))) for x in range(im.width)] for y in range(im.height)]


def picture(p):
    im = Image.new('RGB', (len(p[0]), len(p)))
    im.putdata([tuple(c) for r in p for c in r])
    return im


def save(im, name, enlarge=1):
    if enlarge != 1:
        im = im.resize((im.width * enlarge, im.height * enlarge), Image.LANCZOS)
    im.save(os.path.join(DIR, name), quality=88)
    print(name, im.size, flush=True)


def two_by_two(im):
    out = Image.new('RGB', (im.width * 2, im.height * 2))
    for a in (0, 1):
        for b in (0, 1):
            out.paste(im, (a * im.width, b * im.height))
    return out


def photo(name):
    return Image.open(os.path.join(HERE, name)).convert('RGB')


if __name__ == '__main__':
    which = sys.argv[1:]

    def wanted(name):
        return not which or name in which

    if wanted('moon'):
        b = photo('balloon-moon.jpg').resize((224 * K, 175 * K), Image.LANCZOS)
        save(b, 'moon-before.webp')
        save(picture(P.fill(rows(b), P.ellipse(224 * K, 175 * K, 177 * K, 45 * K, 18 * K, 18 * K))), 'moon-after.webp')
    lake = photo('lake-jokulsarlon.jpg').crop((0, 0, 1600, 1000)).resize((320 * K, 200 * K), Image.LANCZOS)
    L = rows(lake)
    if wanted('floe'):
        floe = P.ellipse(320 * K, 200 * K, 175 * K, 121 * K, 30 * K, 9 * K)
        part = (130 * K, 100 * K, 220 * K, 140 * K)
        save(lake.crop(part), 'floe-original.webp', 3)
        save(picture(P.fill(L, floe)).crop(part), 'floe-membrane.webp', 3)
        beside = [[row[max(0, x - 50 * K)] for x in range(len(row))] for row in L]
        save(picture(P.clone(L, beside, floe)).crop(part), 'floe-water.webp', 3)
    if wanted('balloon'):
        small = photo('balloon-moon.jpg').crop((170, 340, 1010, 1180)).resize((60 * K, 60 * K), Image.LANCZOS)
        src = [row[:] for row in L]
        B = rows(small)
        for i in range(60 * K):
            for j in range(60 * K):
                src[8 * K + i][230 * K + j] = B[i][j]
        mask = P.ellipse(320 * K, 200 * K, 260 * K, 39 * K, 24 * K, 27 * K)
        part = (180 * K, 0, 320 * K, 80 * K)
        pasted = [[src[y][x] if mask[y][x] else L[y][x] for x in range(320 * K)] for y in range(200 * K)]
        save(picture(pasted).crop(part), 'balloon-paste.webp', 2)
        save(picture(P.clone(L, src, mask)).crop(part), 'balloon-clone.webp', 2)
    if wanted('text'):
        bricks = rows(cover(Image.open(os.path.join(DIR, '..', 'image-quilting', 'bilder', 'bricks-wall.jpg')).convert('RGB'),
                            240 * K, 160 * K))
        text = rows(text_picture(240 * K, 160 * K, 40 * K))
        mask = P.box(240 * K, 160 * K, 24 * K, 56 * K, 215 * K + 1, 103 * K + 1)
        save(picture(P.clone(bricks, text, mask)), 'text-clone.webp')
        save(picture(P.clone_mixed(bricks, text, mask)), 'text-mixed.webp')
    if wanted('decolor'):
        box = photo('phone-box-chester.jpg').resize((224 * K, 168 * K), Image.LANCZOS)
        save(picture(P.decolor(rows(box), P.ellipse(224 * K, 168 * K, 112 * K, 84 * K, 34 * K, 80 * K))), 'phone-box.webp')
    if wanted('red'):
        b = photo('balloon-moon.jpg').resize((224 * K, 175 * K), Image.LANCZOS)
        save(picture(P.decolor(rows(b), P.ellipse(224 * K, 175 * K, 85 * K, 106 * K, 52 * K, 54 * K))), 'balloon-red.webp')
    if wanted('tile'):
        beans = coffee(96 * K)
        save(two_by_two(beans), 'coffee-repeat.webp')
        save(two_by_two(picture(P.tileable(rows(beans)))), 'coffee-tile.webp')
