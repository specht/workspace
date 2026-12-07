# Median Cut und Dithering: dither genau wie im Paper, ohne Grenze für die Werte (der Stand vor »Die Schlieren«), nach Heckbert,
# »Color Image Quantization for Frame Buffer Display« (SIGGRAPH 1982).
# Eine Farbe ist eine Liste [r, g, b] mit Werten von 0 bis 255, ein Bild
# eine Liste von Farben, Zeile für Zeile.


# Measuring Quantization Error: der Abstand zweier Farben, im Quadrat
def distance(a, b):
    return (a[0] - b[0]) ** 2 + (a[1] - b[1]) ** 2 + (a[2] - b[2]) ** 2


# Phase 3: die Farbe der Palette, die einer Farbe am nächsten liegt
def nearest(color, palette):
    best = palette[0]
    for p in palette:
        if distance(color, p) < distance(color, best):
            best = p
    return best


# Phase 4: das Bild neu zeichnen, jedes Pixel in der nächsten Farbe
def redraw(pixels, palette):
    return [nearest(color, palette) for color in pixels]


# Phase 1: 5 statt 8 Bit je Farbe, auf ein Vielfaches von 8 abgerundet
def coarse(color):
    return [v - v % 8 for v in color]


# Phase 2, der Popularity Algorithm: die k häufigsten groben Farben
def popularity(pixels, k):
    counts = {}
    for color in pixels:
        key = tuple(coarse(color))
        counts[key] = counts.get(key, 0) + 1
    ranked = sorted(counts, key=lambda key: -counts[key])
    return [list(key) for key in ranked[:k]]


# Median Cut: die Richtung, in der die Farben am weitesten auseinanderliegen
def longest_side(colors):
    ranges = [max(color[c] for color in colors) - min(color[c] for color in colors) for c in range(3)]
    return ranges.index(max(ranges))


# eine Box am Median teilen: nach der längsten Seite sortieren, halbieren
def split(colors):
    c = longest_side(colors)
    ordered = sorted(colors, key=lambda color: color[c])
    half = len(ordered) // 2
    return [ordered[:half], ordered[half:]]


# die Farbe, die eine Box vertritt: der Mittelwert, gerundet
def average(colors):
    return [round(sum(color[c] for color in colors) / len(colors)) for c in range(3)]


# Phase 2, Median Cut: so lange die Box mit den meisten Farben teilen,
# bis es k Boxen sind; jede gibt ihren Mittelwert
def median_cut(pixels, k):
    boxes = [pixels]
    while len(boxes) < k:
        i = max(range(len(boxes)), key=lambda j: len(boxes[j]))
        if len(boxes[i]) < 2:
            break
        a, b = split(boxes[i])
        boxes[i:i + 1] = [a, b]
    return [average(box) for box in boxes]


# Phase 4 mit Dithering: der Fehler jedes Pixels geht zu 3/8 nach rechts,
# zu 3/8 nach unten und zu 1/4 schräg nach rechts unten; was über den Rand
# fällt, verfällt. Dazu, was das Paper nicht sagt: jeder Wert bleibt
# zwischen 0 und 255, sonst wächst der Fehler, wo die Palette eine Farbe
# nicht mischen kann, und läuft als Schliere durchs Bild.
def dither(pixels, width, palette):
    work = [list(color) for color in pixels]
    height = len(pixels) // width
    out = [None] * len(pixels)
    for y in range(height):
        for x in range(width):
            i = y * width + x
            chosen = nearest(work[i], palette)
            out[i] = chosen
            error = [work[i][c] - chosen[c] for c in range(3)]
            for dx, dy, share in [(1, 0, 3 / 8), (0, 1, 3 / 8), (1, 1, 1 / 4)]:
                if x + dx < width and y + dy < height:
                    n = work[(y + dy) * width + x + dx]
                    for c in range(3):
                        n[c] += error[c] * share
    return out


# Üben und knobeln: die vier Gewichte, wie Floyd und Steinberg sie 1975
# angaben und wie sie heute in den Lehrbüchern stehen
def dither_classic(pixels, width, palette):
    work = [list(color) for color in pixels]
    height = len(pixels) // width
    out = [None] * len(pixels)
    for y in range(height):
        for x in range(width):
            i = y * width + x
            chosen = nearest(work[i], palette)
            out[i] = chosen
            error = [work[i][c] - chosen[c] for c in range(3)]
            for dx, dy, share in [(1, 0, 7 / 16), (-1, 1, 3 / 16), (0, 1, 5 / 16), (1, 1, 1 / 16)]:
                if 0 <= x + dx < width and y + dy < height:
                    n = work[(y + dy) * width + x + dx]
                    for c in range(3):
                        n[c] = min(255, max(0, n[c] + error[c] * share))
    return out


# Üben und knobeln: ein Schritt von Lloyds Verfahren: jede Farbe der Palette
# wird der Mittelwert der Pixel, die ihr am nächsten liegen; eine Farbe, der
# kein Pixel am nächsten liegt, bleibt
def improve(pixels, palette):
    groups = [[] for _ in palette]
    for color in pixels:
        best = 0
        for j in range(len(palette)):
            if distance(color, palette[j]) < distance(color, palette[best]):
                best = j
        groups[best].append(color)
    return [average(groups[j]) if groups[j] else p for j, p in enumerate(palette)]
