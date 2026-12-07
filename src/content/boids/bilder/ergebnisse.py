#!/usr/bin/env python3
"""Frames of the flock for »Ein Schwarm aus drei Regeln«, computed with
stufen/boids.js and the settings of static/boids/viewer.js (150 boids,
160 × 90 body lengths, the same start), drawn as the viewer draws them:

- schwarm.webp: all three rules at 1, after 900 steps
- ohne-abstand.webp: Collision Avoidance at 0, after 900 steps
- ganze-mitte.webp: Flock Centering to the centre of all boids, after 900 steps

    src/content/boids/bilder/ergebnisse.py

Node runs the simulation, Pillow draws.
"""
import json
import math as m
import os
import subprocess
from PIL import Image, ImageDraw

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.dirname(HERE)
STEPS = 900

JS = r"""
const fs = require('fs'), vm = require('vm');
vm.runInThisContext(fs.readFileSync(process.argv[1], 'utf8'));
const [sep, whole, steps] = [Number(process.argv[2]), process.argv[3] === '1', Number(process.argv[4])];
const WIDTH = 160, HEIGHT = 90, COUNT = 150, MAX_SPEED = 0.6, MAX_ACCEL = 0.04, RADIUS = 8;
let s = 1987;
const r = () => { s = (s * 1103515245 + 12345) % 2147483648; return s / 2147483648; };
let flock = Array.from({ length: COUNT }, () => {
    const a = r() * Math.PI * 2;
    return { pos: [r() * WIDTH, r() * HEIGHT], vel: [Math.cos(a) * 0.4, Math.sin(a) * 0.4] };
});
const strength = [sep, 1, 1];
for (let t = 0; t < steps; t++) {
    flock = flock.map((boid) => {
        const near = neighbors(boid, flock, RADIUS);
        const wishes = [separation(boid, near), alignment(boid, near), cohesion(boid, whole ? flock.filter((o) => o !== boid) : near)];
        const requests = wishes.map((w, i) => scale(truncate(w, 1), strength[i] * MAX_ACCEL));
        return step(boid, combine(requests, MAX_ACCEL), MAX_SPEED, WIDTH, HEIGHT);
    });
}
console.log(JSON.stringify(flock));
"""


def simulate(sep, whole):
    out = subprocess.run(['node', '-e', JS, os.path.join(OUT, 'stufen', 'boids.js'), str(sep), '1' if whole else '0', str(STEPS)],
                         check=True, capture_output=True, text=True, timeout=120).stdout
    return json.loads(out)


def draw(flock, name):
    W, H, K = 1200, 675, 3        # the viewer's canvas, drawn three times as large and scaled down
    S = W / 160 * K
    im = Image.new('RGB', (W * K, H * K), (16, 20, 31))
    g = ImageDraw.Draw(im)
    for i, b in enumerate(flock):
        a = m.atan2(b['vel'][1], b['vel'][0]); c, s = m.cos(a), m.sin(a)
        x, y = b['pos'][0] * S, b['pos'][1] * S
        z = K
        pts = [(x + c * 9 * z, y + s * 9 * z), (x - c * 5 * z - s * 4.5 * z, y - s * 5 * z + c * 4.5 * z), (x - c * 5 * z + s * 4.5 * z, y - s * 5 * z - c * 4.5 * z)]
        g.polygon(pts, fill=(242, 193, 78) if i % 10 == 0 else (223, 230, 243))
    im.resize((W, H), Image.LANCZOS).save(os.path.join(OUT, name), quality=88)
    print(name)


if __name__ == '__main__':
    draw(simulate(1, False), 'schwarm.webp')
    draw(simulate(0, False), 'ohne-abstand.webp')
    draw(simulate(1, True), 'ganze-mitte.webp')
