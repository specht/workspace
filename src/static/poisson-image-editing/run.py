# Zeigt, was deine Funktionen in poisson.py aus einem Bild machen. Hier musst
# du nichts ändern. Aufruf, zum Beispiel:
#
#   python3 run.py moon
#
# Möglich sind moon und floe (fill), water und balloon (clone), paste (der
# Ballon nur hineinkopiert), text (clone) und mixed (clone_mixed), decolor,
# repeat (die Kaffeebohnen nur zwei mal zwei nebeneinander) und tile (tileable).
# Das Ergebnis steht danach in result.png.
import sys
import time
from PIL import Image
from poisson import box, ellipse, fill, clone, clone_mixed, decolor, tileable

SCENES = 'moon, floe, water, paste, balloon, text, mixed, decolor, repeat und tile'


def load(name):
    photo = Image.open(name).convert('RGB')
    return [[list(photo.getpixel((x, y))) for x in range(photo.width)] for y in range(photo.height)]


def balloon_scene():
    lake = load('lake.png')
    balloon = load('hot-air-balloon.png')
    src = [row[:] for row in lake]
    for i in range(60):
        for j in range(60):
            src[8 + i][230 + j] = balloon[i][j]
    return lake, src, ellipse(320, 200, 260, 39, 24, 27)


def repeat(rows):
    height, width = len(rows), len(rows[0])
    return [[rows[y % height][x % width] for x in range(2 * width)] for y in range(2 * height)]


if len(sys.argv) < 2:
    sys.exit(f'Aufruf: python3 run.py moon\nMöglich sind {SCENES}.')
scene = sys.argv[1]
started = time.time()
if scene == 'moon':
    result = fill(load('balloon.png'), ellipse(224, 175, 177, 45, 18, 18))
elif scene == 'floe':
    result = fill(load('lake.png'), ellipse(320, 200, 175, 121, 30, 9))
elif scene == 'water':
    lake = load('lake.png')
    beside = [[row[max(0, x - 50)] for x in range(len(row))] for row in lake]
    result = clone(lake, beside, ellipse(320, 200, 175, 121, 30, 9))
elif scene == 'paste':
    lake, src, mask = balloon_scene()
    result = [[src[y][x] if mask[y][x] else lake[y][x] for x in range(320)] for y in range(200)]
elif scene == 'balloon':
    result = clone(*balloon_scene())
elif scene in ('text', 'mixed'):
    mask = box(240, 160, 24, 56, 215, 103)
    result = (clone if scene == 'text' else clone_mixed)(load('bricks.png'), load('text.png'), mask)
elif scene == 'decolor':
    result = decolor(load('phone-box.png'), ellipse(224, 168, 112, 84, 34, 80))
elif scene == 'repeat':
    result = repeat(load('coffee.png'))
elif scene == 'tile':
    result = tileable(load('coffee.png'))
    if isinstance(result, list) and result and isinstance(result[0], list):
        result = repeat(result)
else:
    sys.exit(f'Unbekannt: {scene}. Möglich sind {SCENES}.')
if not isinstance(result, list) or not result or not isinstance(result[0], list):
    sys.exit(f'Für {scene} gibt deine Funktion noch kein Bild zurück, keine Liste von Zeilen.')
seconds = time.time() - started

out = Image.new('RGB', (len(result[0]), len(result)))
out.putdata([tuple(min(255, max(0, round(v))) for v in c) for row in result for c in row])
out.save('result.png')
print(f'{out.width} × {out.height} Pixel in {seconds:.1f} s, gespeichert in result.png')
