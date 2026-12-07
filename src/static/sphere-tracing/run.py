# Zeigt, was deine Funktionen in tracing.py zeichnen. Hier musst du nichts
# ändern. Aufruf, zum Beispiel:
#
#   python3 run.py depth scene
#
# Erst, was gezeichnet wird: depth (je weiter weg, desto dunkler), normals (die
# Normale als Farbe), light (Licht und Schatten), steps (die Zahl der
# Schritte: blau wenige, grün mehr, rot sehr viele) oder soft (weiche
# Schatten, Üben und knobeln). Dann die Szene: scene, carved, blended oder
# lava. Das Bild steht danach in result.png, 160 × 120 Pixel.
import sys
import time
from PIL import Image
import tracing

W, H = 160, 120
EYE = [0, 1.6, -4]
MODES = ['depth', 'normals', 'light', 'steps', 'soft']
SCENES = ['scene', 'carved', 'blended', 'lava']
mode = sys.argv[1] if len(sys.argv) > 1 else 'depth'
name = sys.argv[2] if len(sys.argv) > 2 else 'scene'
if mode not in MODES or name not in SCENES:
    sys.exit('Aufruf: python3 run.py depth scene (statt depth: ' + ', '.join(MODES) + '; statt scene: ' + ', '.join(SCENES) + ')')
distance = getattr(tracing, name)


def ray(i, j):
    u = (2 * (i + 0.5) / W - 1) * W / H
    v = 1 - 2 * (j + 0.5) / H
    return tracing.normalize([u, v - 0.25, 1.6])


def number(v):
    return isinstance(v, (int, float)) and not isinstance(v, bool)


def ramp(n):
    # wie Harts »work image«: blau bis 10 Schritte, grün um 50, rot ab 100
    stops = [(0, (30, 60, 200)), (10, (40, 110, 230)), (50, (40, 190, 80)), (100, (230, 40, 30))]
    for (a, ca), (b, cb) in zip(stops, stops[1:]):
        if n <= b:
            s = (n - a) / (b - a)
            return tuple(round(x + (y - x) * s) for x, y in zip(ca, cb))
    return stops[-1][1]


SKY = (172, 196, 222)
started = time.time()
pixels, hits = [], 0
for j in range(H):
    for i in range(W):
        d = ray(i, j)
        if mode == 'steps':
            n = tracing.steps(EYE, d, distance)
            if not isinstance(n, int):
                sys.exit('steps gibt noch keine ganze Zahl zurück.')
            pixels.append(ramp(n))
            continue
        t = tracing.trace(EYE, d, distance)
        if t is not None and not number(t):
            sys.exit('trace gibt noch keine Zahl zurück (und auch nicht None).')
        if t is None:
            pixels.append((24, 28, 40) if mode in ('depth', 'normals') else SKY)
            continue
        hits += 1
        p = tracing.add(EYE, tracing.scale(d, t))
        if mode == 'depth':
            pixels.append((round(250 * max(0.08, 1 - t / 12)),) * 3)
            continue
        n = tracing.normal(p, distance)
        if not (isinstance(n, list) and len(n) == 3 and all(number(x) for x in n)):
            sys.exit('normal gibt noch keinen Vektor [x, y, z] zurück.')
        if mode == 'normals':
            pixels.append(tuple(round(127.5 + 127.5 * x) for x in n))
            continue
        if mode == 'light':
            b = tracing.light(p, n, distance)
            if not number(b):
                sys.exit('light gibt noch keine Zahl zurück.')
        else:
            s = tracing.soft_shadow(tracing.add(p, tracing.scale(n, 0.01)), 4, distance)
            if not number(s):
                sys.exit('soft_shadow gibt noch keine Zahl zurück.')
            b = 0.2 + 0.8 * max(0, tracing.dot(n, tracing.LIGHT)) * s
        pixels.append(tuple(round(255 * min(1, max(0, b)) * c) for c in (1, 0.96, 0.9)))
out = Image.new('RGB', (W, H))
out.putdata(pixels)
out.resize((W * 2, H * 2), Image.NEAREST).save('result.png')
note = '' if hits or mode == 'steps' else ' Kein Strahl trifft etwas: Gibt trace schon ein t zurück?'
print(f'{mode} von {name} in {time.time() - started:.1f} s, gespeichert in result.png.{note}')
