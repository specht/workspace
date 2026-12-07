# Median Cut und Dithering: dither genau wie im Paper, ohne Grenze für die Werte (der Stand vor »Die Schlieren«), nach Heckbert,
# »Color Image Quantization for Frame Buffer Display« (SIGGRAPH 1982).
# Eine Farbe ist ein Array [r, g, b] mit Werten von 0 bis 255, ein Bild
# eine Liste von Farben, Zeile für Zeile.

# Measuring Quantization Error: der Abstand zweier Farben, im Quadrat
def distance(a, b)
    (a[0] - b[0])**2 + (a[1] - b[1])**2 + (a[2] - b[2])**2
end

# Phase 3: die Farbe der Palette, die einer Farbe am nächsten liegt
def nearest(color, palette)
    best = palette[0]
    palette.each do |p|
        best = p if distance(color, p) < distance(color, best)
    end
    best
end

# Phase 4: das Bild neu zeichnen, jedes Pixel in der nächsten Farbe
def redraw(pixels, palette)
    pixels.map { |color| nearest(color, palette) }
end

# Phase 1: 5 statt 8 Bit je Farbe, auf ein Vielfaches von 8 abgerundet
def coarse(color)
    color.map { |v| v - v % 8 }
end

# Phase 2, der Popularity Algorithm: die k häufigsten groben Farben
def popularity(pixels, k)
    counts = Hash.new(0)
    pixels.each { |color| counts[coarse(color)] += 1 }
    counts.sort_by { |_color, count| -count }.first(k).map { |color, _count| color }
end

# Median Cut: die Richtung, in der die Farben am weitesten auseinanderliegen
def longest_side(colors)
    (0..2).max_by { |c| colors.map { |color| color[c] }.max - colors.map { |color| color[c] }.min }
end

# eine Box am Median teilen: nach der längsten Seite sortieren, halbieren
def split(colors)
    c = longest_side(colors)
    sorted = colors.sort_by { |color| color[c] }
    half = sorted.size / 2
    [sorted[0...half], sorted[half..]]
end

# die Farbe, die eine Box vertritt: der Mittelwert, gerundet
def average(colors)
    (0..2).map { |c| (colors.sum { |color| color[c] }.to_f / colors.size).round }
end

# Phase 2, Median Cut: so lange die Box mit den meisten Farben teilen,
# bis es k Boxen sind; jede gibt ihren Mittelwert
def median_cut(pixels, k)
    boxes = [pixels]
    while boxes.size < k
        i = boxes.each_index.max_by { |j| boxes[j].size }
        break if boxes[i].size < 2

        a, b = split(boxes[i])
        boxes[i, 1] = [a, b]
    end
    boxes.map { |box| average(box) }
end

# Phase 4 mit Dithering: der Fehler jedes Pixels geht zu 3/8 nach rechts,
# zu 3/8 nach unten und zu 1/4 schräg nach rechts unten; was über den Rand
# fällt, verfällt. Dazu, was das Paper nicht sagt: jeder Wert bleibt
# zwischen 0 und 255, sonst wächst der Fehler, wo die Palette eine Farbe
# nicht mischen kann, und läuft als Schliere durchs Bild.
def dither(pixels, width, palette)
    work = pixels.map(&:dup)
    height = pixels.size / width
    out = Array.new(pixels.size)
    height.times do |y|
        width.times do |x|
            i = y * width + x
            chosen = nearest(work[i], palette)
            out[i] = chosen
            error = (0..2).map { |c| work[i][c] - chosen[c] }
            [[1, 0, 3.0 / 8], [0, 1, 3.0 / 8], [1, 1, 1.0 / 4]].each do |dx, dy, share|
                next unless x + dx < width && y + dy < height

                n = work[(y + dy) * width + x + dx]
                3.times { |c| n[c] += error[c] * share }
            end
        end
    end
    out
end

# Üben und knobeln: die vier Gewichte, wie Floyd und Steinberg sie 1975
# angaben und wie sie heute in den Lehrbüchern stehen
def dither_classic(pixels, width, palette)
    work = pixels.map(&:dup)
    height = pixels.size / width
    out = Array.new(pixels.size)
    height.times do |y|
        width.times do |x|
            i = y * width + x
            chosen = nearest(work[i], palette)
            out[i] = chosen
            error = (0..2).map { |c| work[i][c] - chosen[c] }
            [[1, 0, 7.0 / 16], [-1, 1, 3.0 / 16], [0, 1, 5.0 / 16], [1, 1, 1.0 / 16]].each do |dx, dy, share|
                next unless x + dx >= 0 && x + dx < width && y + dy < height

                n = work[(y + dy) * width + x + dx]
                3.times { |c| n[c] = (n[c] + error[c] * share).clamp(0, 255) }
            end
        end
    end
    out
end

# Üben und knobeln: ein Schritt von Lloyds Verfahren: jede Farbe der Palette
# wird der Mittelwert der Pixel, die ihr am nächsten liegen; eine Farbe, der
# kein Pixel am nächsten liegt, bleibt
def improve(pixels, palette)
    groups = palette.map { [] }
    pixels.each do |color|
        best = 0
        palette.each_index { |j| best = j if distance(color, palette[j]) < distance(color, palette[best]) }
        groups[best] << color
    end
    palette.each_with_index.map { |p, j| groups[j].empty? ? p : average(groups[j]) }
end
