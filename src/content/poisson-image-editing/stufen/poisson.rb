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
OMEGA = 1.9          # für die Überrelaxation

# Ab hier schreibst du.

def neighbors(x, y, width, height)
    [[x - 1, y], [x + 1, y], [x, y - 1], [x, y + 1]].select do |qx, qy|
        qx >= 0 && qx < width && qy >= 0 && qy < height
    end
end

def sweep(f, mask, b, omega = 1.0)
    height = f.size
    width = f[0].size
    largest = 0.0
    height.times do |y|
        width.times do |x|
            next unless mask[y][x]
            n = neighbors(x, y, width, height)
            total = b[y][x]
            n.each { |qx, qy| total += f[qy][qx] }
            new = f[y][x] + omega * (total / n.size - f[y][x])
            largest = [largest, (new - f[y][x]).abs].max
            f[y][x] = new
        end
    end
    largest
end

def solve(f, mask, b, omega = 1.0)
    count = 0
    while count < MAX_SWEEPS
        count += 1
        break if sweep(f, mask, b, omega) < LIMIT
    end
    count
end

def fill(picture, mask)
    zero = grid(picture[0].size, picture.size, 0.0)
    channels = (0..2).map do |c|
        f = channel(picture, c)
        solve(f, mask, zero, OMEGA)
        f
    end
    combine(*channels)
end

def laplacian(g, x, y)
    n = neighbors(x, y, g[0].size, g.size)
    total = n.size * g[y][x]
    n.each { |qx, qy| total -= g[qy][qx] }
    total
end

def clone(dest, src, mask)
    channels = (0..2).map do |c|
        f = channel(dest, c)
        g = channel(src, c)
        b = Array.new(g.size) { |y| Array.new(g[0].size) { |x| mask[y][x] ? laplacian(g, x, y) : 0.0 } }
        solve(f, mask, b, OMEGA)
        f
    end
    combine(*channels)
end

def mixed_guidance(fs, g, x, y)
    total = 0.0
    neighbors(x, y, g[0].size, g.size).each do |qx, qy|
        d = fs[y][x] - fs[qy][qx]
        s = g[y][x] - g[qy][qx]
        total += d.abs > s.abs ? d : s
    end
    total
end

def clone_mixed(dest, src, mask)
    channels = (0..2).map do |c|
        f = channel(dest, c)
        g = channel(src, c)
        b = Array.new(g.size) { |y| Array.new(g[0].size) { |x| mask[y][x] ? mixed_guidance(f, g, x, y) : 0.0 } }
        solve(f, mask, b, OMEGA)
        f
    end
    combine(*channels)
end

def decolor(picture, mask)
    clone(grey(picture), picture, mask)
end

def tileable(picture)
    height = picture.size
    width = picture[0].size
    mask = box(width, height, 1, 1, width - 2, height - 2)
    channels = (0..2).map do |c|
        g = channel(picture, c)
        f = channel(picture, c)
        width.times { |x| f[0][x] = f[height - 1][x] = (g[0][x] + g[height - 1][x]) / 2 }
        height.times { |y| f[y][0] = f[y][width - 1] = (g[y][0] + g[y][width - 1]) / 2 }
        corner = (g[0][0] + g[0][width - 1] + g[height - 1][0] + g[height - 1][width - 1]) / 4
        f[0][0] = f[0][width - 1] = f[height - 1][0] = f[height - 1][width - 1] = corner
        b = Array.new(height) { |y| Array.new(width) { |x| mask[y][x] ? laplacian(g, x, y) : 0.0 } }
        solve(f, mask, b, OMEGA)
        f[0...height - 1].map { |row| row[0...width - 1] }
    end
    combine(*channels)
end
