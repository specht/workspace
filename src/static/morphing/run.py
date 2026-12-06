# Zeigt, was deine Funktionen in morph.py aus den beiden Gesichtern machen.
# Hier musst du nichts ändern. Aufruf, zum Beispiel:
#
#   python3 run.py morph 0.5
#
# fade (nur überblenden), warp (nur das erste Gesicht verbiegen) oder morph,
# dann t von 0 bis 1. Das Bild steht danach in result.png. Damit es nicht zu
# lange dauert, rechnet run.py mit 128 × 128 Pixeln statt 256 × 256.
import json
import sys
import time
import numpy
from PIL import Image
from morph import interpolate_lines, warp_point, blend

A, B, P = 1.0, 2.0, 0.5
SIZE = 128
if len(sys.argv) < 3 or sys.argv[1] not in ('fade', 'warp', 'morph'):
    sys.exit('Aufruf: python3 run.py morph 0.5 (oder fade, warp)')
mode, t = sys.argv[1], float(sys.argv[2])


def load_face(file):
    image = Image.open(file).convert('RGB').resize((SIZE, SIZE), Image.LANCZOS)
    return numpy.asarray(image).reshape(-1, 3).tolist()


face_a, face_b = load_face('face-a.png'), load_face('face-b.png')
lines = json.load(open('lines.json'))
f = SIZE / 256
lines_a = [[[v * f for v in pt] for pt in l] for l in lines['a']]
lines_b = [[[v * f for v in pt] for pt in l] for l in lines['b']]
lines_t = interpolate_lines(lines_a, lines_b, t)


def sample(face, pt):
    return face[min(SIZE - 1, max(0, round(pt[1]))) * SIZE + min(SIZE - 1, max(0, round(pt[0])))]


started = time.time()
data = []
for y in range(SIZE):
    for x in range(SIZE):
        if mode == 'fade':
            c = blend(face_a[y * SIZE + x], face_b[y * SIZE + x], t)
        elif mode == 'warp':
            c = sample(face_a, warp_point([x, y], lines_t, lines_a, A, B, P))
        else:
            c = blend(sample(face_a, warp_point([x, y], lines_t, lines_a, A, B, P)),
                      sample(face_b, warp_point([x, y], lines_t, lines_b, A, B, P)), t)
        if not isinstance(c, list) or len(c) != 3:
            sys.exit(f'Für das Pixel ({x}, {y}) kommt keine Farbe heraus.')
        data.append(tuple(min(255, max(0, round(v))) for v in c))
out = Image.fromarray(numpy.array(data, dtype=numpy.uint8).reshape(SIZE, SIZE, 3))
out.save('result.png')
print(f'{mode} bei t = {t} in {time.time() - started:.1f} s, gespeichert in result.png')
