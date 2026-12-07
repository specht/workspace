# Poisson Image Editing: alle Funktionen fertig, nach Patrick Pérez, Michel
# Gangnet und Andrew Blake, »Poisson Image Editing« (SIGGRAPH 2003).
# Eine Farbe ist ein Array [r, g, b] mit Werten von 0 bis 255, ein Bild ein
# Array von Zeilen, jede Zeile ein Array von Farben: bild[y][x] ist das Pixel
# in Zeile y und Spalte x. Gerechnet wird mit einem Kanal nach dem anderen:
# ein Kanal ist ein Array von Zeilen mit Kommazahlen, eine Maske (Omega im
# Paper) ein Array von Zeilen mit true und false.

# Gegeben: ein Kanal aus einem Bild, drei Kanäle zurück zu einem Bild
# (gerundet, auf 0 bis 255 begrenzt), ein Kanal voller gleicher Zahlen.
def channel(picture, c)
    picture.map { |row| row.map { |color| color[c].to_f } }
end

def combine(red, green, blue)
    byte = ->(v) { (v + 0.5).floor.clamp(0, 255) }
    Array.new(red.size) do |y|
        Array.new(red[0].size) { |x| [byte.(red[y][x]), byte.(green[y][x]), byte.(blue[y][x])] }
    end
end

def grid(width, height, value)
    Array.new(height) { Array.new(width, value) }
end

# Gegeben: Masken, ein Rechteck von left bis right und von top bis bottom
# (jeweils mit dem Rand) und eine Ellipse um (cx, cy) mit den Radien rx und ry.
def box(width, height, left, top, right, bottom)
    Array.new(height) { |y| Array.new(width) { |x| x.between?(left, right) && y.between?(top, bottom) } }
end

def ellipse(width, height, cx, cy, rx, ry)
    Array.new(height) do |y|
        Array.new(width) { |x| ((x - cx).to_f / rx)**2 + ((y - cy).to_f / ry)**2 <= 1 }
    end
end

# Gegeben: ein Bild in Graustufen, mit der Helligkeit jeder Farbe.
def grey(picture)
    picture.map do |row|
        row.map do |c|
            v = (0.299 * c[0] + 0.587 * c[1] + 0.114 * c[2] + 0.5).floor
            [v, v, v]
        end
    end
end

LIMIT = 0.01         # aufhören, wenn sich kein Pixel mehr um so viel ändert
MAX_SWEEPS = 5000    # aber spätestens nach so vielen Durchgängen
OMEGA = 1.0          # für die Überrelaxation

# Ab hier schreibst du.

def neighbors(x, y, width, height)
end

def sweep(f, mask, b)
end

def solve(f, mask, b)
end

def fill(picture, mask)
end

def laplacian(g, x, y)
end

def clone(dest, src, mask)
end

def mixed_guidance(fs, g, x, y)
end

def clone_mixed(dest, src, mask)
end

def decolor(picture, mask)
end

def tileable(picture)
end
