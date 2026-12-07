#!/usr/bin/env python3
"""Pictures of results for »Sphere Tracing«, drawn by stufen/tracing.js in
Node with the camera and colours of the runners (static/sphere-tracing/
viewer.js), 480 x 360 with four rays per pixel:

- depth, normals, light, steps of the scene; light of carved, blended, lava;
  soft shadows of the scene
- blended and lava without their division, to show what goes wrong

    src/content/sphere-tracing/bilder/ergebnisse.py
"""
import os
import subprocess
from PIL import Image

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.dirname(HERE)
W, H, SS = 480, 360, 2

JS = r"""
const fs = require('fs');
eval(fs.readFileSync(process.argv[1], 'utf8') + `
// the two scenes without their division by the Lipschitz bound
function blendedUndivided(p) {
    const melted = blend(sphere(p, [-0.2, 1, 1], 1), torus(p, [1.1, 0.3, 0.6], 0.8, 0.3), 0.6, 0.6, 2);
    return union(plane(p, 0), melted);
}
function lavaUndivided(p) {
    return union(plane(p, 0), sphere(p, [0, 1, 1], 1) + 0.3 * noise(scale(p, 2)));
}
globalThis.T = { scene, carved, blended, lava, blendedUndivided, lavaUndivided, trace, steps, normal, light,
                 softShadow, add, scale, dot, normalize, LIGHT };
`);
const [mode, name, W, H] = [process.argv[2], process.argv[3], Number(process.argv[4]), Number(process.argv[5])];
const distance = T[name];
const EYE = [0, 1.6, -4], SKY = [172, 196, 222];
function ramp(n) {
    const stops = [[0, [30, 60, 200]], [10, [40, 110, 230]], [50, [40, 190, 80]], [100, [230, 40, 30]]];
    for (let k = 1; k < stops.length; k++) {
        const [a, ca] = stops[k - 1], [b, cb] = stops[k];
        if (n <= b) return ca.map((x, c) => x + (cb[c] - x) * (n - a) / (b - a));
    }
    return stops[stops.length - 1][1];
}
const out = Buffer.alloc(W * H * 3);
for (let j = 0; j < H; j++) {
    for (let i = 0; i < W; i++) {
        const u = (2 * (i + 0.5) / W - 1) * W / H, v = 1 - 2 * (j + 0.5) / H;
        const d = T.normalize([u, v - 0.25, 1.6]);
        let c;
        if (mode === 'steps') c = ramp(T.steps(EYE, d, distance));
        else {
            const t = T.trace(EYE, d, distance);
            if (t === null) c = mode === 'depth' || mode === 'normals' ? [24, 28, 40] : SKY;
            else {
                const p = T.add(EYE, T.scale(d, t));
                if (mode === 'depth') { const g = 250 * Math.max(0.08, 1 - t / 12); c = [g, g, g]; }
                else {
                    const n = T.normal(p, distance);
                    if (mode === 'normals') c = n.map((x) => 127.5 + 127.5 * x);
                    else {
                        const b = mode === 'light' ? T.light(p, n, distance)
                            : 0.2 + 0.8 * Math.max(0, T.dot(n, T.LIGHT)) * T.softShadow(T.add(p, T.scale(n, 0.01)), 4, distance);
                        c = [1, 0.96, 0.9].map((f) => 255 * Math.min(1, Math.max(0, b)) * f);
                    }
                }
            }
        }
        for (let k = 0; k < 3; k++) out[(j * W + i) * 3 + k] = Math.max(0, Math.min(255, Math.round(c[k])));
    }
}
process.stdout.write(out);
"""

PICTURES = [('depth', 'scene'), ('normals', 'scene'), ('light', 'scene'), ('steps', 'scene'), ('light', 'carved'),
            ('light', 'blended'), ('light', 'blendedUndivided'), ('light', 'lava'), ('light', 'lavaUndivided'),
            ('soft', 'scene')]
NAMES = {'blendedUndivided': 'blended-undivided', 'lavaUndivided': 'lava-undivided'}

for mode, scene in PICTURES:
    raw = subprocess.run(['node', '-e', JS, os.path.join(OUT, 'stufen', 'tracing.js'), mode, scene, str(W * SS), str(H * SS)],
                         check=True, capture_output=True, timeout=600).stdout
    im = Image.frombytes('RGB', (W * SS, H * SS), raw).resize((W, H), Image.LANCZOS)
    file = f'{mode}-{NAMES.get(scene, scene)}.webp' if mode != 'light' or scene == 'scene' else f'{NAMES.get(scene, scene)}.webp'
    im.save(os.path.join(OUT, file), quality=88)
    print(file)
