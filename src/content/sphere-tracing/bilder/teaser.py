#!/usr/bin/env python3
"""The card of »Sphere Tracing«: three bodies on a floor, each a part of the
page: a sphere melted into a torus (the blend of Appendix D.2, divided by
√2), a sphere deformed by noise (Appendix F, divided by its Lipschitz bound,
the noise of the page's files) and a sphere with a cube cut out (difference,
Section 2.5). Sphere traced as in Figure 1 with numpy, only the rays still
on their way in each step; soft shadows after Quilez (after the paper) and
a little darkening in creases; SS × SS rays per pixel against the stairs at
the edges.

    src/content/sphere-tracing/bilder/teaser.py [WIDTH HEIGHT OUT SS]

writes teaser.webp (1600 x 900, 3 x 3 rays per pixel) into the activity's
folder.
"""
import os
import sys
import numpy as np
from PIL import Image

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), 'stufen'))
import tracing as T  # noqa: E402  (the permutation table of the noise)

W, H = (int(sys.argv[1]), int(sys.argv[2])) if len(sys.argv) > 2 else (1600, 900)
OUT = sys.argv[3] if len(sys.argv) > 3 else os.path.join(os.path.dirname(HERE), 'teaser.webp')
SS = int(sys.argv[4]) if len(sys.argv) > 4 else 3
PERM = np.array(T._PERM)
GRAD = np.array(T._GRAD, float)
LIGHT = np.array([-0.55, 0.9, -0.45]); LIGHT /= np.linalg.norm(LIGHT)
BLUE, ORANGE, GREEN = np.array([0.13, 0.36, 0.88]), np.array([0.88, 0.33, 0.10]), np.array([0.15, 0.63, 0.26])
FLOOR_COLOUR, SKY = np.array([0.9, 0.89, 0.87]), np.array([0.90, 0.89, 0.87])


def noise(p):
    """the noise of stufen/tracing.py for many points at once"""
    i = np.floor(p).astype(int)
    f = p - i
    u = f * f * (3 - 2 * f)

    def corner(a, b, c):
        g = GRAD[PERM[(PERM[(PERM[(i[:, 0] + a) & 255] + i[:, 1] + b) & 255] + i[:, 2] + c) & 255] % 12]
        return (g * (f - np.array([a, b, c]))).sum(-1)

    def lerp(a, b, t):
        return a + (b - a) * t
    x, y, z = u[:, 0], u[:, 1], u[:, 2]
    return lerp(lerp(lerp(corner(0, 0, 0), corner(1, 0, 0), x), lerp(corner(0, 1, 0), corner(1, 1, 0), x), y),
                lerp(lerp(corner(0, 0, 1), corner(1, 0, 1), x), lerp(corner(0, 1, 1), corner(1, 1, 1), x), y), z)


def sphere(p, c, r):
    return np.linalg.norm(p - np.array(c), axis=-1) - r


def torus(p, c, big, small):
    q = p - np.array(c)
    return np.hypot(np.hypot(q[:, 0], q[:, 2]) - big, q[:, 1]) - small


def box(p, c, size):
    return np.abs(p - np.array(c)).max(-1) - size


def blend(fa, fb, r):
    ga, gb = np.maximum(1 - fa / r, 0), np.maximum(1 - fb / r, 0)
    inside = r * (1 - np.sqrt(ga * ga + gb * gb))
    return np.where(ga + gb > 0, inside, np.minimum(fa, fb))


def melted(p):
    return blend(sphere(p, [-2.75, 0.72, 0.55], 0.72), torus(p, [-1.75, 0.2, 0.15], 0.62, 0.2), 0.35) / np.sqrt(2)


def lava(p):
    return (sphere(p, [0.05, 0.85, 0.7], 0.85) + 0.22 * noise(p * 2.4)) / (1 + 0.22 * 2.4 * T.NOISE_LIPSCHITZ)


def carved(p):
    return np.maximum(sphere(p, [2.2, 0.8, 0.35], 0.8), -box(p, [2.62, 1.22, -0.07], 0.5))


def scene(p):
    return np.minimum(np.minimum(np.minimum(melted(p), lava(p)), carved(p)), p[:, 1])


def march(origin, d, far=60.0, steps=700):
    """t of the first surface for each ray, inf for a miss; only the rays
    still on their way are computed in each step"""
    t = np.zeros(len(d))
    result = np.full(len(d), np.inf)
    active = np.arange(len(d))
    for _ in range(steps):
        if not len(active):
            break
        h = scene(origin[active] + d[active] * t[active, None])
        hit = h < 0.0005
        result[active[hit]] = t[active[hit]]
        t[active] += h
        active = active[~hit & (t[active] < far)]
    return result


def normal(p):
    e = np.eye(3) * 2e-4
    g = np.stack([scene(p + e[k]) - scene(p - e[k]) for k in range(3)], -1)
    return g / np.linalg.norm(g, axis=-1, keepdims=True)


def soft_shadow(p, k=12.0):
    res = np.ones(len(p))
    t = np.full(len(p), 0.02)
    active = np.arange(len(p))
    for _ in range(160):
        if not len(active):
            break
        h = scene(p[active] + LIGHT * t[active, None])
        res[active] = np.minimum(res[active], k * h / t[active])
        t[active] += np.clip(h, 0.01, 0.4)
        active = active[(res[active] > 0.001) & (t[active] < 20)]
    return np.clip(res, 0, 1)


def occlusion(p, n):
    o, w = np.zeros(len(p)), 1.0
    for i in range(1, 6):
        h = 0.03 * i
        o += w * (h - scene(p + n * h))
        w *= 0.6
    return np.clip(1 - 3 * o, 0, 1)


def shade(fx, fy):
    """colours for the pixel positions fx, fy (x to the right, y down)"""
    eye, look = np.array([0.3, 1.25, -4.4]), np.array([-0.02, 0.6, 0.45])
    f = (look - eye) / np.linalg.norm(look - eye)
    r = np.cross([0, 1, 0], f); r /= np.linalg.norm(r)
    u = np.cross(f, r)
    ux = (2 * fx - W) / H
    uy = (H - 2 * fy) / H
    d = f * 2.0 + ux[:, None] * r + uy[:, None] * u
    d /= np.linalg.norm(d, axis=-1, keepdims=True)
    origin = np.broadcast_to(eye, d.shape)
    t = march(origin, d)
    colour = np.tile(SKY, (len(d), 1))
    hit = np.isfinite(t)
    p = eye + d[hit] * t[hit, None]
    n = normal(p)
    floor = p[:, 1] < 0.002
    a, b, c = melted(p), lava(p), carved(p)
    base = np.where((a < b) & (a < c), 0, np.where(b < c, 1, 2))
    base = np.array([BLUE, ORANGE, GREEN])[base]
    base[floor] = FLOOR_COLOUR
    diffuse = np.maximum((n * LIGHT).sum(-1), 0) * soft_shadow(p + n * 0.003)
    sky_light = 0.5 + 0.5 * n[:, 1]
    half = LIGHT - d[hit]; half /= np.linalg.norm(half, axis=-1, keepdims=True)
    spec = np.where(floor, 0, np.maximum((n * half).sum(-1), 0) ** 40 * 0.5)
    lit = base * ((0.14 + 0.16 * sky_light) * occlusion(p, n))[:, None] + base * (0.75 * diffuse)[:, None] + (spec * diffuse)[:, None]
    fog = np.where(floor, 1 - np.exp(-0.03 * np.maximum(t[hit] - 8, 0) ** 2), 0)
    colour[hit] = lit * (1 - fog[:, None]) + SKY * fog[:, None]
    return np.clip(colour, 0, 1)


image = np.zeros((H, W, 3))
BAND = 60
for y0 in range(0, H, BAND):
    ys, xs = np.mgrid[y0:min(H, y0 + BAND), 0:W].astype(float)
    acc = np.zeros(ys.shape + (3,))
    for i in range(SS):
        for j in range(SS):
            fx = (xs + (i + 0.5) / SS).ravel()
            fy = (ys + (j + 0.5) / SS).ravel()
            acc += shade(fx, fy).reshape(ys.shape + (3,))
    image[y0:y0 + ys.shape[0]] = acc / SS ** 2
    print(f'{min(H, y0 + BAND)} / {H}', flush=True)
Image.fromarray((image * 255 + 0.5).astype(np.uint8)).save(OUT, quality=90)
print(OUT)
