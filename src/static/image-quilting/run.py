# Zeigt, was deine Funktionen in quilting.py aus einem Beispiel machen. Hier
# musst du nichts ändern. Aufruf, zum Beispiel:
#
#   python3 run.py bricks quilt
#
# Beispiel: bricks, pebbles, coffee oder eine eigene PNG-Datei; dann random
# (Blöcke ohne Wahl), quilt oder seamless; wenn du willst, die Blockgröße,
# die Zahl der Blöcke je Zeile und eine Zahl für den Zufall. Das Ergebnis
# steht danach in result.png; bei quilt und seamless liegt es in tiles.png
# noch einmal viermal nebeneinander, zwei mal zwei.
import sys
import time
from PIL import Image
from quilting import seed, pick, blank, paste, positions, block, quilt, quilt_seamless

SIZES = {'bricks': 24, 'pebbles': 20, 'coffee': 16}

if len(sys.argv) < 3:
    sys.exit('Aufruf: python3 run.py bricks quilt [Blockgröße] [Blöcke] [Zufall]')
name, mode = sys.argv[1], sys.argv[2]
file = name if name.endswith('.png') else f'{name}.png'
size = int(sys.argv[3]) if len(sys.argv) > 3 else SIZES.get(name, 20)
count = int(sys.argv[4]) if len(sys.argv) > 4 else 8
seed(int(sys.argv[5]) if len(sys.argv) > 5 else 1)

photo = Image.open(file).convert('RGB')
sample = [[list(photo.getpixel((x, y))) for x in range(photo.width)] for y in range(photo.height)]
overlap = max(2, size // 6)

started = time.time()
if mode == 'random':
    result = blank(count * size, count * size)
    corners = positions(sample, size, 1)
    for r in range(count):
        for c in range(count):
            p = pick(corners)
            paste(result, r * size, c * size, block(sample, p[0], p[1], size))
elif mode == 'quilt':
    result = quilt(sample, size, overlap, count, count)
elif mode == 'seamless':
    result = quilt_seamless(sample, size, overlap, count, count)
else:
    sys.exit(f'Unbekannt: {mode}. Möglich sind random, quilt und seamless.')
if not isinstance(result, list) or not result or not isinstance(result[0], list):
    sys.exit(f'{mode} gibt noch kein Bild zurück, keine Liste von Zeilen.')
seconds = time.time() - started


def picture(rows):
    out = Image.new('RGB', (len(rows[0]), len(rows)))
    out.putdata([tuple(min(255, max(0, round(v))) for v in c) for row in rows for c in row])
    return out


out = picture(result)
out.save('result.png')
if mode != 'random':
    tiles = Image.new('RGB', (out.width * 2, out.height * 2))
    for a in (0, 1):
        for b in (0, 1):
            tiles.paste(out, (a * out.width, b * out.height))
    tiles.save('tiles.png')
print(f'{len(result[0])} × {len(result)} Pixel aus Blöcken mit {size} Pixeln, Überlappung {overlap}, in {seconds:.1f} s')
print('gespeichert in result.png' + (' und tiles.png' if mode != 'random' else ''))
