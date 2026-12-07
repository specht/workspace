"""Computes the expected values of every code task of perlin-noise from the
Python reference and prints them as JSON: {task: [(call_spec, expected), ...]}.
call_spec = (function, args, kind); kind 'num' rounds to 3 places, 'color'
rounds each of three numbers to whole numbers, 'diff' is the continuity
check.

    python3 src/content/perlin-noise/bilder/cases.py src/content/perlin-noise/stufen > /tmp/cases.json
"""
import json, sys
sys.path.insert(0, sys.argv[1])
import textures as t

SPL = [[0, 0, 0], [100, 200, 40], [200, 0, 80]]

def smoother(x):
    return x * x * x * (x * (x * 6 - 15) + 10)

spec = {
    'fade': [('fade', [0], 'num'), ('fade', [1], 'num'), ('fade', [0.5], 'num'), ('fade', [0.25], 'num'), ('fade', [0.9], 'num')],
    'lerp': [('lerp', [2, 10, 0.25], 'num'), ('lerp', [-1, 1, 0.5], 'num'), ('lerp', [3, 7, 0], 'num'), ('lerp', [3, 7, 1], 'num')],
    'corner': [('corner', [2, 3, 2, 3], 'num'), ('corner', [2, 3, 2.5, 3.25], 'num'), ('corner', [-1, 3, -0.5, 3.5], 'num')],
    # straight line first: these hold for fade(t) = t as for the smooth curve
    'geradlinig': [('fade', [0], 'num'), ('fade', [0.5], 'num'), ('fade', [1], 'num')],
    # only whole and half positions in the cell, where fade(t) = t and the
    # smooth curve agree: noise passes with either
    'noise': [('noise', [2, 3], 'num'), ('noise', [2.5, 3.5], 'num'), ('noise', [-1.5, 4], 'num'), ('noise', [0.5, 2.5], 'num'), ('noise', [[2.9999, 3.5], [3.0001, 3.5]], 'diff')],
    'fractal': [('fractal', [1.3, 2.7, 1], 'num'), ('fractal', [1.3, 2.7, 4], 'num'), ('fractal', [0.4, 5.1, 6], 'num')],
    'turbulence': [('turbulence', [1.3, 2.7, 0.1], 'num'), ('turbulence', [1.3, 2.7, 2], 'num'), ('turbulence', [0.4, 5.1, 0.01], 'num')],
    'spline': [('spline', [0.25, SPL], 'color'), ('spline', [0.75, SPL], 'color'), ('spline', [-1, SPL], 'color'), ('spline', [1, SPL], 'color'), ('spline', [2, SPL], 'color')],
    'langweilig': [('boringMarble', [0, 0], 'color'), ('boringMarble', [1.3, 2.7], 'color'), ('boringMarble', [5.3, 2.8], 'color')],
    'marmor': [('marble', [1.3, 2.7, 0.1], 'color'), ('marble', [3.6, 1.1, 0.05], 'color'), ('marble', [0.7, 1.9, 0.05], 'color')],
    'wolken': [('clouds', [1.3, 2.7, 0.1], 'color'), ('clouds', [0.7, 1.9, 0.05], 'color'), ('clouds', [5.3, 2.8, 0.05], 'color')],
    'corona': [('corona', [3, 3, 0.1], 'color'), ('corona', [4.1, 3.2, 0.05], 'color'), ('corona', [5.9, 0.2, 0.1], 'color')],
    'glatter': [('smootherFade', [0.25], 'num'), ('smootherFade', [0.5], 'num'), ('smootherFade', [0.9], 'num'), ('smootherFade', [1], 'num')],
}
fn = {'boringMarble': t.boring_marble, 'smootherFade': smoother}
out = {}
for task, cases in spec.items():
    res = []
    for name, args, kind in cases:
        f = fn.get(name) or getattr(t, name)
        if kind == 'diff':
            v = round(f(*args[0]) - f(*args[1]), 2) + 0.0
        else:
            v = f(*args)
            v = round(v, 3) + 0.0 if kind == 'num' else [round(c) for c in v]
        res.append([name, args, kind, v])
    out[task] = res
print(json.dumps(out))
