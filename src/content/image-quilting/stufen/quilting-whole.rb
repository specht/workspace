# Image Quilting: alle Funktionen fertig, nach Alexei A. Efros und William T.
# Freeman, »Image Quilting for Texture Synthesis and Transfer« (SIGGRAPH 2001).
# Eine Farbe ist ein Array [r, g, b] mit Werten von 0 bis 255, ein Bild ein
# Array von Zeilen, jede Zeile ein Array von Farben: bild[y][x] ist das Pixel
# in Zeile y und Spalte x.

# Gegeben: ein Zufall, der in jeder Sprache dieselben Zahlen liefert.
$state = 1

def seed(n)
    $state = n % 2147483647
    $state = 1 if $state == 0
end

def pick(items)
    $state = $state * 48271 % 2147483647
    items[$state % items.size]
end

# Gegeben: ein schwarzes Bild, ein Block ins Bild kopiert, die Ecken der
# Blöcke im Beispiel, die infrage kommen (alle STRIDE Pixel einer).
def blank(height, width)
    Array.new(height) { Array.new(width) { [0, 0, 0] } }
end

def paste(out, y, x, candidate)
    candidate.size.times do |i|
        candidate.size.times { |j| out[y + i][x + j] = candidate[i][j] }
    end
end

def positions(sample, size, stride)
    (0..sample.size - size).step(stride).flat_map do |y|
        (0..sample[0].size - size).step(stride).map { |x| [y, x] }
    end
end

TOLERANCE = 0.1
STRIDE = 2

# Ab hier schreibst du.

def block(image, y, x, size)
    image[y, size].map { |row| row[x, size] }
end

def difference(a, b)
    (a[0] - b[0])**2 + (a[1] - b[1])**2 + (a[2] - b[2])**2
end

def overlap_error(out, y, x, candidate, overlap)
    total = 0
    size = candidate.size
    size.times do |i|
        size.times do |j|
            if (x > 0 && j < overlap) || (y > 0 && i < overlap)
                total += difference(candidate[i][j], out[y + i][x + j])
            end
        end
    end
    total
end

def choose(errors, tolerance)
    best = errors.min
    (0...errors.size).select { |i| errors[i] <= best * (1 + tolerance) }
end

def cumulative(e)
end

def cut(big_e)
end

def paste_cut(out, y, x, candidate, overlap)
end

def quilt(sample, size, overlap, columns, rows)
    step = size - overlap
    out = blank(rows * step + overlap, columns * step + overlap)
    blocks = positions(sample, size, STRIDE).map { |p| block(sample, p[0], p[1], size) }
    rows.times do |r|
        columns.times do |c|
            y = r * step
            x = c * step
            errors = blocks.map { |b| overlap_error(out, y, x, b, overlap) }
            paste(out, y, x, blocks[pick(choose(errors, TOLERANCE))])
        end
    end
    out
end

def wrapped_error(out, y, x, candidate, overlap)
end

def paste_seamless(out, y, x, candidate, overlap)
end

def quilt_seamless(sample, size, overlap, columns, rows)
end
