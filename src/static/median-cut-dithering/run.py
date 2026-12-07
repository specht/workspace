# Zeigt, was deine Funktionen in quantize.py aus einem Foto machen. Hier
# musst du nichts ändern. Aufruf, zum Beispiel:
#
#   python3 run.py street.png median_cut 16 dither
#
# Foto: street.png oder aurora.png; Palette: fixed, popularity oder
# median_cut; dann die Zahl der Farben und, wenn du willst, dither.
# Das Ergebnis steht danach in result.png. Damit es schneller geht, wird das
# Foto vorher auf 500 Pixel Breite verkleinert.
import sys
import time
import numpy
from PIL import Image
from quantize import popularity, median_cut, redraw, dither

FIXED = [[0, 0, 0], [255, 0, 0], [0, 255, 0], [0, 0, 255],
         [255, 255, 0], [255, 0, 255], [0, 255, 255], [255, 255, 255]]

if len(sys.argv) < 3:
    sys.exit('Aufruf: python3 run.py street.png median_cut 16 [dither]')
file, method = sys.argv[1], sys.argv[2]
k = int(sys.argv[3]) if len(sys.argv) > 3 else 16
with_dither = len(sys.argv) > 4 and sys.argv[4] == 'dither'
image = Image.open(file).convert('RGB')
if image.width > 500:
    image = image.resize((500, round(image.height * 500 / image.width)), Image.LANCZOS)
pixels = numpy.asarray(image).reshape(-1, 3).tolist()

started = time.time()
if method == 'fixed':
    palette = FIXED
elif method == 'popularity':
    palette = popularity(pixels, k)
elif method == 'median_cut':
    palette = median_cut(pixels, k)
else:
    sys.exit(f'Unbekannte Palette: {method}')
if not isinstance(palette, list) or not palette:
    sys.exit(f'{method} gibt noch keine Liste von Farben zurück.')
result = dither(pixels, image.width, palette) if with_dither else redraw(pixels, palette)
if not isinstance(result, list) or len(result) != len(pixels):
    sys.exit('Es kommt noch nicht für jedes Pixel eine Farbe heraus.')
seconds = time.time() - started

out = Image.fromarray(numpy.array([[min(255, max(0, round(v))) for v in c] for c in result], dtype=numpy.uint8).reshape(image.height, image.width, 3))
out.save('result.png')
print(f'{len(palette)} Farben: ' + ' '.join(str([round(v) for v in c]) for c in palette))
print(f'{len(pixels)} Pixel in {seconds:.1f} s, gespeichert in result.png')
