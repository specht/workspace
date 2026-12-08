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
  height, width = picture.size, picture[0].size
  Array.new(height) do |y|
    Array.new(width) do |x|
      p = picture[y][x]
      total = 0
      total += difference(p, x + 1 < width ? picture[y][x + 1] : picture[y][x - 1]) if width > 1
      total += difference(p, y + 1 < height ? picture[y + 1][x] : picture[y - 1][x]) if height > 1
      total
    end
  end
end

def remove_columns(picture, k)
  e = energy(picture)
  width = e[0].size
  sums = (0...width).map { |x| e.sum { |row| row[x] } }
  gone = (0...width).sort_by { |x| [sums[x], x] }.first(k)
  picture.map { |row| (0...width).reject { |x| gone.include?(x) }.map { |x| row[x] } }
end

def remove_pixels(picture, k)
  e = energy(picture)
  picture.each_with_index.map do |row, y|
    gone = (0...row.size).sort_by { |x| [e[y][x], x] }.first(k)
    (0...row.size).reject { |x| gone.include?(x) }.map { |x| row[x] }
  end
end

def cumulative(e)
  m = [e[0].dup]
  (1...e.size).each do |y|
    above = m[y - 1]
    m << (0...e[y].size).map { |x| e[y][x] + above[[0, x - 1].max..x + 1].min }
  end
  m
end

def seam(m)
  last = m[-1]
  x = last.index(last.min)
  path = [x]
  (m.size - 2).downto(0) do |y|
    lo = [0, x - 1].max
    row = m[y][lo..x + 1]
    x = lo + row.index(row.min)
    path << x
  end
  path.reverse
end

def remove_seam(grid, path)
  grid.each_with_index.map { |row, y| row[0...path[y]] + row[path[y] + 1..] }
end

def carve(picture, k)
  k.times { picture = remove_seam(picture, seam(cumulative(energy(picture)))) }
  picture
end

def transpose(grid)
  (0...grid[0].size).map { |x| (0...grid.size).map { |y| grid[y][x] } }
end

def carve_height(picture, k)
  transpose(carve(transpose(picture), k))
end

def remove_object(picture, mask)
  while mask.any? { |row| row.any? }
    e = energy(picture)
    e.each_with_index do |row, y|
      row.each_index { |x| row[x] = REMOVE if mask[y][x] }
    end
    path = seam(cumulative(e))
    picture = remove_seam(picture, path)
    mask = remove_seam(mask, path)
  end
  picture
end

def first_seams(picture, k)
  places = picture.map { |row| (0...row.size).to_a }
  seams = []
  k.times do
    path = seam(cumulative(energy(picture)))
    seams << path.each_with_index.map { |x, y| places[y][x] }
    picture = remove_seam(picture, path)
    places = remove_seam(places, path)
  end
  seams
end

def widen(picture, k)
  width = picture[0].size
  doubled = picture.map { {} }
  first_seams(picture, k).each do |path|
    path.each_with_index { |x, y| doubled[y][x] = true }
  end
  picture.each_with_index.map do |row, y|
    new_row = []
    (0...width).each do |x|
      new_row << row[x]
      next unless doubled[y][x]
      right = x + 1 < width ? row[x + 1] : row[x]
      new_row << (0...3).map { |c| (row[x][c] + right[c]) / 2 }
    end
    new_row
  end
end

def index_map(picture, k)
  v = picture.map { |row| Array.new(row.size, k) }
  first_seams(picture, k).each_with_index do |path, t|
    path.each_with_index { |x, y| v[y][x] = t }
  end
  v
end

def resize(picture, v, width)
  limit = picture[0].size - width
  picture.each_with_index.map { |row, y| (0...row.size).select { |x| v[y][x] >= limit }.map { |x| row[x] } }
end

def costs(picture, y, x)
  height, width = picture.size, picture[0].size
  at = lambda do |qy, qx|
    qy >= 0 && qy < height && qx >= 0 && qx < width ? picture[qy][qx] : picture[y][x]
  end
  left, right, above = at.(y, x - 1), at.(y, x + 1), at.(y - 1, x)
  up = difference(right, left)
  [up + difference(above, left), up, up + difference(above, right)]
end

def cumulative_forward(picture)
  height, width = picture.size, picture[0].size
  m = [(0...width).map { |x| costs(picture, 0, x)[1] }]
  (1...height).each do |y|
    m << (0...width).map do |x|
      c = costs(picture, y, x)
      options = [m[y - 1][x] + c[1]]
      options << m[y - 1][x - 1] + c[0] if x > 0
      options << m[y - 1][x + 1] + c[2] if x + 1 < width
      options.min
    end
  end
  m
end

def seam_forward(picture, m)
  width = m[0].size
  last = m[-1]
  x = last.index(last.min)
  path = [x]
  (m.size - 1).downto(1) do |y|
    c = costs(picture, y, x)
    best, step = nil, 0
    [-1, 0, 1].each do |dx|
      next unless x + dx >= 0 && x + dx < width
      v = m[y - 1][x + dx] + c[dx + 1]
      best, step = v, dx if best.nil? || v < best
    end
    x += step
    path << x
  end
  path.reverse
end

def carve_forward(picture, k)
  k.times { picture = remove_seam(picture, seam_forward(picture, cumulative_forward(picture))) }
  picture
end
