# Zeigt, was deine Funktionen in seam.rb aus dem Leuchtturm machen. Hier musst
# du nichts ändern. Aufruf, zum Beispiel:
#
#   ruby run.rb energy
#
# Möglich sind energy, columns (remove_columns), pixels (remove_pixels), seam
# (die erste Naht in Rot), narrow (carve), lower (carve_height), mast
# (remove_object), back (der Mast entfernt und das Bild wieder verbreitert),
# seams (die ersten 50 Nähte in Rot), widen, index (index_map, für
# multisize.html) und forward (carve_forward).
# Das Ergebnis steht danach in result.png.
require 'json'
require 'chunky_png'
require_relative 'seam'

SCENES = 'energy, columns, pixels, seam, narrow, lower, mast, back, seams, widen, index und forward'
RED = [225, 30, 30]
MAST = [11, 80, 18, 152]    # das Rechteck um den Mast: links, oben, rechts, unten

def load(name)
  photo = ChunkyPNG::Image.from_file(name)
  Array.new(photo.height) do |y|
    Array.new(photo.width) do |x|
      c = photo[x, y]
      [ChunkyPNG::Color.r(c), ChunkyPNG::Color.g(c), ChunkyPNG::Color.b(c)]
    end
  end
end

def paint(picture, paths)
  result = picture.map { |row| row.map(&:dup) }
  paths.each { |path| path.each_with_index { |x, y| result[y][x] = RED } }
  result
end

def picture?(rows)
  rows.is_a?(Array) && !rows.empty? && rows[0].is_a?(Array) && !rows[0].empty? && rows[0][0].is_a?(Array)
end

abort "Aufruf: ruby run.rb energy\nMöglich sind #{SCENES}." if ARGV.empty?
scene = ARGV[0]
picture = load('lighthouse.png')
width, height = picture[0].size, picture.size
started = Time.now
result =
  case scene
  when 'energy'
    e = energy(picture)
    e && e.map { |row| row.map { |v| [[255, v].min] * 3 } }
  when 'columns' then remove_columns(picture, 112)
  when 'pixels' then remove_pixels(picture, 112)
  when 'seam'
    path = seam(cumulative(energy(picture)))
    path && paint(picture, [path])
  when 'narrow' then carve(picture, 112)
  when 'lower' then carve_height(picture, 50)
  when 'mast', 'back'
    small = remove_object(picture, box(width, height, *MAST))
    scene == 'back' && picture?(small) ? widen(small, width - small[0].size) : small
  when 'seams'
    seams = first_seams(picture, 50)
    seams && paint(picture, seams)
  when 'widen' then widen(picture, 64)
  when 'index'
    v = index_map(picture, 128)
    if v
      File.write('index.json', JSON.generate({ 'k' => 128, 'index' => v }))
      resize(picture, v, 160)
    end
  when 'forward' then carve_forward(picture, 112)
  else abort "Unbekannt: #{scene}. Möglich sind #{SCENES}."
  end
abort "Für #{scene} gibt deine Funktion noch kein Bild zurück, kein Array von Zeilen." unless picture?(result)
seconds = Time.now - started

out = ChunkyPNG::Image.new(result[0].size, result.size)
result.each_with_index do |row, y|
  row.each_with_index { |c, x| out[x, y] = ChunkyPNG::Color.rgb(*c) }
end
out.save('result.png')
puts "#{out.width} × #{out.height} Pixel in #{format('%.1f', seconds)} s, gespeichert in result.png"
puts 'Die Index-Karte steht in index.json. Öffne multisize.html mit »Go Live«.' if scene == 'index'
