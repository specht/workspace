#!/usr/bin/env python3
"""Writes the pictures on the page of »Seam Carving«, computed with the
solution in stufen/seam.py from src/static/seam-carving/lighthouse.png,
twice as large with every pixel kept sharp, as WebP beside the page:

lighthouse, energy, columns, pixels, seam, narrow, scaled (squeezed to the
same width, for comparison), lower, mast, back, seams (the first 50 in red),
repeat (the cheapest seam doubled 64 times over, Figure 8 b), widen,
index-map (the first 128 seams from blue to red, like Figure 13), and
notch-e1 and notch-forward, the foot of the tower after carve and after
carve_forward, four times as large.

    python3 src/content/seam-carving/bilder/ergebnisse.py
"""
import os
import sys
from PIL import Image

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), 'stufen'))
import seam as S  # noqa: E402

OUT = os.path.dirname(HERE)
STATIC = os.path.join(HERE, '..', '..', '..', 'static', 'seam-carving')
RED = [225, 30, 30]
MAST = (11, 80, 18, 152)


def load():
    photo = Image.open(os.path.join(STATIC, 'lighthouse.png')).convert('RGB')
    return [[list(photo.getpixel((x, y))) for x in range(photo.width)] for y in range(photo.height)]


def image(rows):
    out = Image.new('RGB', (len(rows[0]), len(rows)))
    out.putdata([tuple(c) for row in rows for c in row])
    return out


def save(rows, name, scale=2, box=None):
    out = image(rows)
    if box:
        out = out.crop(box)
    out.resize((out.width * scale, out.height * scale), Image.NEAREST).save(os.path.join(OUT, f'{name}.webp'), quality=90)
    print(name, out.width, out.height)


def paint(picture, paths):
    result = [[c[:] for c in row] for row in picture]
    for path in paths:
        for y, x in enumerate(path):
            result[y][x] = RED
    return result


def repeat(picture, k):
    """the cheapest seam doubled k times, each time in the wider picture"""
    for _ in range(k):
        path = S.seam(S.cumulative(S.energy(picture)))
        new = []
        for y, row in enumerate(picture):
            x = path[y]
            right = row[x + 1] if x + 1 < len(row) else row[x]
            new.append(row[:x + 1] + [[(row[x][c] + right[c]) // 2 for c in range(3)]] + row[x + 1:])
        picture = new
    return picture


def colored(picture, V, k):
    """Figure 13: the index of each seam from blue (first) to red (last), the
    pixels no seam removes in grey"""
    rows = []
    for y, row in enumerate(V):
        out = []
        for x, t in enumerate(row):
            if t >= k:
                c = picture[y][x]
                g = (c[0] + c[1] + c[2]) // 6 + 120
                out.append([g, g, g])
            else:
                f = t / (k - 1)
                out.append([int(40 + 200 * f), int(70 + 60 * (1 - abs(2 * f - 1))), int(230 - 200 * f)])
        rows.append(out)
    return rows


if __name__ == '__main__':
    pic = load()
    W, H = len(pic[0]), len(pic)
    save(pic, 'lighthouse')
    save([[[min(255, v)] * 3 for v in row] for row in S.energy(pic)], 'energy')
    save(S.remove_columns(pic, 112), 'columns')
    save(S.remove_pixels(pic, 112), 'pixels')
    save(paint(pic, [S.seam(S.cumulative(S.energy(pic)))]), 'seam')
    narrow = S.carve(pic, 112)
    save(narrow, 'narrow')
    scaled = image(pic).resize((144, H), Image.LANCZOS)
    save([[list(scaled.getpixel((x, y))) for x in range(144)] for y in range(H)], 'scaled')
    save(S.carve_height(pic, 50), 'lower')
    small = S.remove_object(pic, S.box(W, H, *MAST))
    save(small, 'mast')
    save(S.widen(small, W - len(small[0])), 'back')
    save(paint(pic, S.first_seams(pic, 50)), 'seams')
    save(repeat(pic, 64), 'repeat')
    save(S.widen(pic, 64), 'widen')
    save(colored(pic, S.index_map(pic, 128), 128), 'index-map')
    forward = S.carve_forward(pic, 112)
    # the foot of the tower: where its red begins in row 140 of each result
    for rows, name in ((narrow, 'notch-e1'), (forward, 'notch-forward')):
        red = [x for x, c in enumerate(rows[140]) if c[0] > 150 and c[1] < 100]
        left = red[0] - 14
        save(rows, name, 4, (left, 96, left + 48, 156))
