# Seam Carving: alle Funktionen fertig, nach Shai Avidan und Ariel Shamir,
# »Seam Carving for Content-Aware Image Resizing« (SIGGRAPH 2007).
# Eine Farbe ist ein Array [r, g, b] mit Werten von 0 bis 255, ein Bild ein
# Array von Zeilen, jede Zeile ein Array von Farben: bild[y][x] ist das Pixel
# in Zeile y und Spalte x. Eine Naht ist ein Array mit einer Spalte für jede
# Zeile, von oben nach unten.

# Gegeben: wie verschieden zwei Farben sind, die Unterschiede der drei Kanäle
# als Beträge zusammengezählt.
def difference(a, b)
  (a[0] - b[0]).abs + (a[1] - b[1]).abs + (a[2] - b[2]).abs
end

# Gegeben: eine Maske, true in einem Rechteck von left bis right und von top bis
# bottom (jeweils mit dem Rand), sonst false.
def box(width, height, left, top, right, bottom)
  Array.new(height) { |y| Array.new(width) { |x| left <= x && x <= right && top <= y && y <= bottom } }
end

REMOVE = -1000000    # die Energie der Pixel, die verschwinden sollen

# Ab hier schreibst du.

def energy(picture)
end

def remove_columns(picture, k)
end

def remove_pixels(picture, k)
end

def cumulative(e)
end

def seam(m)
end

def remove_seam(grid, path)
end

def carve(picture, k)
end

def transpose(grid)
end

def carve_height(picture, k)
end

def remove_object(picture, mask)
end

def first_seams(picture, k)
end

def widen(picture, k)
end

def index_map(picture, k)
end

def resize(picture, v, width)
end

def costs(picture, y, x)
end

def cumulative_forward(picture)
end

def seam_forward(picture, m)
end

def carve_forward(picture, k)
end
