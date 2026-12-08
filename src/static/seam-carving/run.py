# Zeigt, was deine Funktionen in seam.py aus dem Leuchtturm machen. Hier musst
# du nichts ändern. Aufruf, zum Beispiel:
#
#   python3 run.py energy
#
# Möglich sind energy, columns (remove_columns), pixels (remove_pixels), seam
# (die erste Naht in Rot), narrow (carve), lower (carve_height), mast
# (remove_object), back (der Mast entfernt und das Bild wieder verbreitert),
# seams (die ersten 50 Nähte in Rot), widen, index (index_map, für
# multisize.html) und forward (carve_forward).
# Das Ergebnis steht danach in result.png.
import json
import sys
import time
from PIL import Image
import seam as S

SCENES = 'energy, columns, pixels, seam, narrow, lower, mast, back, seams, widen, index und forward'
RED = [225, 30, 30]
MAST = (11, 80, 18, 152)    # das Rechteck um den Mast: links, oben, rechts, unten


def load(name):
    photo = Image.open(name).convert('RGB')
    return [[list(photo.getpixel((x, y))) for x in range(photo.width)] for y in range(photo.height)]


def paint(picture, paths):
    result = [[c[:] for c in row] for row in picture]
    for path in paths:
        for y, x in enumerate(path):
            result[y][x] = RED
    return result


def is_picture(rows):
    return isinstance(rows, list) and rows and isinstance(rows[0], list) and rows[0] and isinstance(rows[0][0], list)


if len(sys.argv) < 2:
    sys.exit(f'Aufruf: python3 run.py energy\nMöglich sind {SCENES}.')
scene = sys.argv[1]
picture = load('lighthouse.png')
width, height = len(picture[0]), len(picture)
started = time.time()
if scene == 'energy':
    e = S.energy(picture)
    result = e and [[[min(255, v)] * 3 for v in row] for row in e]
elif scene == 'columns':
    result = S.remove_columns(picture, 112)
elif scene == 'pixels':
    result = S.remove_pixels(picture, 112)
elif scene == 'seam':
    path = S.seam(S.cumulative(S.energy(picture)))
    result = path and paint(picture, [path])
elif scene == 'narrow':
    result = S.carve(picture, 112)
elif scene == 'lower':
    result = S.carve_height(picture, 50)
elif scene in ('mast', 'back'):
    result = S.remove_object(picture, S.box(width, height, *MAST))
    if scene == 'back' and is_picture(result):
        result = S.widen(result, width - len(result[0]))
elif scene == 'seams':
    seams = S.first_seams(picture, 50)
    result = seams and paint(picture, seams)
elif scene == 'widen':
    result = S.widen(picture, 64)
elif scene == 'index':
    V = S.index_map(picture, 128)
    if V:
        with open('index.json', 'w') as f:
            json.dump({'k': 128, 'index': V}, f)
        result = S.resize(picture, V, 160)
    else:
        result = None
elif scene == 'forward':
    result = S.carve_forward(picture, 112)
else:
    sys.exit(f'Unbekannt: {scene}. Möglich sind {SCENES}.')
if not is_picture(result):
    sys.exit(f'Für {scene} gibt deine Funktion noch kein Bild zurück, keine Liste von Zeilen.')
seconds = time.time() - started

out = Image.new('RGB', (len(result[0]), len(result)))
out.putdata([tuple(c) for row in result for c in row])
out.save('result.png')
print(f'{out.width} × {out.height} Pixel in {seconds:.1f} s, gespeichert in result.png')
if scene == 'index':
    print('Die Index-Karte steht in index.json. Öffne multisize.html mit »Go Live«.')
