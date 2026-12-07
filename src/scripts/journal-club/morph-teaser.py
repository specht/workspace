#!/usr/bin/env python3
"""The teaser of the morphing paper (Journal Club, docs/plan-journal-club.md):
two portraits and the morph halfway between them, by Beier and Neely's method
(»Feature-Based Image Metamorphosis«, SIGGRAPH 1992), as a card of 16:9.

    src/scripts/journal-club/morph-teaser.py OUT.webp            the card (src/content/morphing/bilder/teaser-base.webp;
                                                                 paper-on-teaser.py then lays the paper's first page on it)
    src/scripts/journal-club/morph-teaser.py OUT.png --compare   halfway: only cross-faded beside warped and cross-faded
    src/scripts/journal-club/morph-teaser.py OUT.png --lines     both portraits with their lines and the morph

The pairs of lines are in morph-lines.json beside this script, the portraits
in src/static/journal-club/portraits. The portraits are not changed before
the morph: the lines do the matching. Only the layout of the card crops and
scales each panel, so that the eyes and the bottom of the collar sit at the
same height in all three.
"""

import json
import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), '..'))
import drawings_container  # noqa: E402
drawings_container.ensure()

import numpy as np  # noqa: E402
from PIL import Image, ImageDraw  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(os.path.dirname(HERE)))
PORTRAITS = os.path.join(REPO, 'src/static/journal-club/portraits')

# Beier and Neely's constants: weight = (length^p / (a + distance))^b
A_CONST, B_CONST, P_CONST = 4.0, 2.0, 0.5

spec = json.load(open(os.path.join(HERE, 'morph-lines.json')))
pairs = spec['pairs']
names = [p['name'] for p in pairs]
LA = np.array([p['a'] for p in pairs], dtype=np.float32)
LB = np.array([p['b'] for p in pairs], dtype=np.float32)


def load(name):
    return np.asarray(Image.open(os.path.join(PORTRAITS, name + '.jpg')).convert('RGB'), dtype=np.float32)


A, B = load(spec['a']), load(spec['b'])
H, W = A.shape[:2]
ys, xs = np.mgrid[0:H, 0:W].astype(np.float32)


def warp(src, src_lines, dst_lines):
    """For every pixel of the result: where does it come from in src? (the paper's reverse mapping)"""
    dsx = np.zeros((H, W), np.float32)
    dsy = np.zeros((H, W), np.float32)
    weights = np.zeros((H, W), np.float32)
    for (px, py, qx, qy), (spx, spy, sqx, sqy) in zip(dst_lines, src_lines):
        dx, dy = qx - px, qy - py
        length = np.hypot(dx, dy)
        sx, sy = sqx - spx, sqy - spy
        slength = np.hypot(sx, sy)
        rx, ry = xs - px, ys - py
        u = (rx * dx + ry * dy) / (length * length)     # along the line, 0 at P, 1 at Q
        v = (rx * -dy + ry * dx) / length               # distance from the line, in pixels
        x_src = spx + u * sx + v * -sy / slength
        y_src = spy + u * sy + v * sx / slength
        dist = np.where(u < 0, np.hypot(rx, ry), np.where(u > 1, np.hypot(xs - qx, ys - qy), np.abs(v)))
        w = (length ** P_CONST / (A_CONST + dist)) ** B_CONST
        dsx += (x_src - xs) * w
        dsy += (y_src - ys) * w
        weights += w
    sx = np.clip(xs + dsx / weights, 0, W - 1.001)
    sy = np.clip(ys + dsy / weights, 0, H - 1.001)
    x0, y0 = sx.astype(np.int32), sy.astype(np.int32)
    fx, fy = (sx - x0)[..., None], (sy - y0)[..., None]
    return ((src[y0, x0] * (1 - fx) + src[y0, x0 + 1] * fx) * (1 - fy)
            + (src[y0 + 1, x0] * (1 - fx) + src[y0 + 1, x0 + 1] * fx) * fy)


def morph(t):
    lines = LA + (LB - LA) * t
    return warp(A, LA, lines) * (1 - t) + warp(B, LB, lines) * t


def picture(a):
    return Image.fromarray(np.clip(a, 0, 255).astype(np.uint8))


def card(out):
    pw, gap, height = 528, 8, 900
    eye_y, collar_y = 372.0, 862.0
    left_eye, right_eye = names.index('left eye, corner to corner'), names.index('right eye, corner to corner')
    collar = names.index('collar 3')    # it ends at the lowest point of the collar

    def panel(im, ls):
        ex = (ls[left_eye, 0] + ls[left_eye, 2] + ls[right_eye, 0] + ls[right_eye, 2]) / 4
        ey = (ls[left_eye, 1] + ls[left_eye, 3] + ls[right_eye, 1] + ls[right_eye, 3]) / 4
        s = (collar_y - eye_y) / (ls[collar, 3] - ey)
        pad = 300   # the border repeated, so that no empty strip shows
        padded = Image.fromarray(np.pad(np.clip(im, 0, 255).astype(np.uint8), ((pad, pad), (pad, pad), (0, 0)), mode='edge'))
        return padded.transform((pw, height), Image.AFFINE,
                                (1 / s, 0, ex - pw / 2 / s + pad, 0, 1 / s, ey - eye_y / s + pad), resample=Image.BICUBIC)

    panels = [panel(A, LA), panel(morph(0.5), LA + (LB - LA) * 0.5), panel(B, LB)]
    sheet = Image.new('RGB', (3 * pw + 2 * gap, height), (28, 30, 36))
    for k, p in enumerate(panels):
        sheet.paste(p, (k * (pw + gap), 0))
    sheet.save(out, quality=88) if out.endswith('.webp') else sheet.save(out)


def compare(out):
    sheet = Image.new('RGB', (2 * W + 16, H), (28, 30, 36))
    sheet.paste(picture(A * 0.5 + B * 0.5), (0, 0))
    sheet.paste(picture(morph(0.5)), (W + 16, 0))
    sheet.resize((sheet.width // 2, sheet.height // 2), Image.LANCZOS).save(out)


def with_lines(out):
    shown = []
    for im, ls in [(A, LA), (morph(0.5), LA + (LB - LA) * 0.5), (B, LB)]:
        p = picture(im)
        d = ImageDraw.Draw(p)
        for k, (px, py, qx, qy) in enumerate(ls):
            colour = ((k * 67) % 255, (k * 131 + 80) % 255, (k * 199 + 160) % 255)
            d.line([(px, py), (qx, qy)], fill=colour, width=4)
            d.ellipse([qx - 6, qy - 6, qx + 6, qy + 6], fill=colour)
        shown.append(p.resize((W // 2, H // 2), Image.LANCZOS))
    sheet = Image.new('RGB', (3 * W // 2, H // 2))
    for k, p in enumerate(shown):
        sheet.paste(p, (k * W // 2, 0))
    sheet.save(out)


if __name__ == '__main__':
    if len(sys.argv) < 2:
        sys.exit(__doc__)
    out = sys.argv[1]
    if '--compare' in sys.argv:
        compare(out)
    elif '--lines' in sys.argv:
        with_lines(out)
    else:
        card(out)
