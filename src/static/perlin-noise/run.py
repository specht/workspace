# Zeigt, was deine Funktionen in textures.py zeichnen. Hier musst du nichts
# ändern. Aufruf, zum Beispiel:
#
#   python3 run.py marble
#
# noise, fractal, turbulence, boring_marble, marble, clouds oder corona.
# Das Bild zeigt x und y von 0 bis 6, 300 × 300 Pixel, und steht danach in
# result.png.
import sys
import time
from PIL import Image
import textures as t

SIZE = 300
if len(sys.argv) < 2:
    sys.exit('Aufruf: python3 run.py marble (oder noise, fractal, turbulence, boring_marble, clouds, corona)')
texture = sys.argv[1]
pixel = 6 / SIZE
gray = lambda v: [v * 255] * 3
colors = {
    'noise': lambda x, y: gray(0.5 + 0.5 * t.noise(x, y)),
    'fractal': lambda x, y: gray(0.5 + 0.5 * t.fractal(x, y, 6)),
    'turbulence': lambda x, y: gray(t.turbulence(x, y, pixel)),
    'boring_marble': lambda x, y: t.boring_marble(x, y),
    'marble': lambda x, y: t.marble(x, y, pixel),
    'clouds': lambda x, y: t.clouds(x, y, pixel),
    'corona': lambda x, y: t.corona(x, y, pixel),
}
if texture not in colors:
    sys.exit(f'Unbekannte Textur: {texture}')
started = time.time()
image = Image.new('RGB', (SIZE, SIZE))
data = []
for py in range(SIZE):
    for px in range(SIZE):
        c = colors[texture](px * pixel, py * pixel)
        if not isinstance(c, list) or len(c) != 3:
            sys.exit(f'{texture} gibt für ({px * pixel}, {py * pixel}) keine Farbe zurück.')
        data.append(tuple(min(255, max(0, round(v))) for v in c))
image.putdata(data)
image.save('result.png')
print(f'{texture} in {time.time() - started:.1f} s, gespeichert in result.png')
