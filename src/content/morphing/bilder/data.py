#!/usr/bin/env python3
"""The starter data of »Ein Gesicht wird ein anderes«: portrait-01 and
portrait-05 of the Journal Club (generated portraits, made for morphing),
256 x 256 pixels, and the 57 pairs of lines of src/scripts/journal-club/
morph-lines.json scaled to them, as lines.json:

    { "a": [[[px, py], [qx, qy]], ...], "b": [...], "names": [...] }

    src/content/morphing/bilder/data.py
"""
import json
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, '..', '..', '..', '..'))
sys.path.insert(0, os.path.join(REPO, 'src', 'scripts'))
import drawings_container  # noqa: E402
drawings_container.ensure()

from PIL import Image  # noqa: E402

SIZE = 256
OUT = os.path.join(REPO, 'src/static/morphing')
for name, target in [('portrait-01', 'face-a.png'), ('portrait-05', 'face-b.png')]:
    im = Image.open(os.path.join(REPO, 'src/static/journal-club/portraits', name + '.jpg')).convert('RGB')
    im.resize((SIZE, SIZE), Image.LANCZOS).save(os.path.join(OUT, target), optimize=True)
spec = json.load(open(os.path.join(REPO, 'src/scripts/journal-club/morph-lines.json')))
f = SIZE / 1254
def line(l):
    return [[round(l[0] * f, 1), round(l[1] * f, 1)], [round(l[2] * f, 1), round(l[3] * f, 1)]]
data = {'a': [line(p['a']) for p in spec['pairs']], 'b': [line(p['b']) for p in spec['pairs']], 'names': [p['name'] for p in spec['pairs']]}
with open(os.path.join(OUT, 'lines.json'), 'w') as out:
    out.write('{\n  "a": ' + json.dumps(data['a']) + ',\n  "b": ' + json.dumps(data['b']) + ',\n  "names": ' + json.dumps(data['names'], ensure_ascii=False) + '\n}\n')
