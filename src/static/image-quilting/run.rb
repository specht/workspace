# Zeigt, was deine Funktionen in quilting.rb aus einem Beispiel machen. Hier
# musst du nichts ändern. Aufruf, zum Beispiel:
#
#   ruby run.rb bricks quilt
#
# Beispiel: bricks, pebbles, coffee oder eine eigene PNG-Datei; dann random
# (Blöcke ohne Wahl), quilt oder seamless; wenn du willst, die Blockgröße,
# die Zahl der Blöcke je Zeile und eine Zahl für den Zufall. Das Ergebnis
# steht danach in result.png; bei quilt und seamless liegt es in tiles.png
# noch einmal viermal nebeneinander, zwei mal zwei.
require 'chunky_png'
require_relative 'quilting'

SIZES = { 'bricks' => 24, 'pebbles' => 20, 'coffee' => 16 }.freeze

name, mode, size, count, number = ARGV
abort 'Aufruf: ruby run.rb bricks quilt [Blockgröße] [Blöcke] [Zufall]' unless name && mode
file = name.end_with?('.png') ? name : "#{name}.png"
size = (size || SIZES.fetch(name, 20)).to_i
count = (count || 8).to_i
seed((number || 1).to_i)

photo = ChunkyPNG::Image.from_file(file)
sample = Array.new(photo.height) do |y|
    Array.new(photo.width) do |x|
        p = photo[x, y]
        [ChunkyPNG::Color.r(p), ChunkyPNG::Color.g(p), ChunkyPNG::Color.b(p)]
    end
end
overlap = [2, size / 6].max

started = Time.now
result = case mode
         when 'random'
             out = blank(count * size, count * size)
             corners = positions(sample, size, 1)
             count.times do |r|
                 count.times do |c|
                     p = pick(corners)
                     paste(out, r * size, c * size, block(sample, p[0], p[1], size))
                 end
             end
             out
         when 'quilt' then quilt(sample, size, overlap, count, count)
         when 'seamless' then quilt_seamless(sample, size, overlap, count, count)
         else abort "Unbekannt: #{mode}. Möglich sind random, quilt und seamless."
         end
abort "#{mode} gibt noch kein Bild zurück, kein Array von Zeilen." unless result.is_a?(Array) && result[0].is_a?(Array)
seconds = Time.now - started

def picture(rows, copies)
    height = rows.size
    width = rows[0].size
    out = ChunkyPNG::Image.new(width * copies, height * copies)
    (height * copies).times do |y|
        (width * copies).times do |x|
            c = rows[y % height][x % width]
            out[x, y] = ChunkyPNG::Color.rgb(*c.map { |v| v.round.clamp(0, 255) })
        end
    end
    out
end

picture(result, 1).save('result.png')
picture(result, 2).save('tiles.png') unless mode == 'random'
puts "#{result[0].size} × #{result.size} Pixel aus Blöcken mit #{size} Pixeln, Überlappung #{overlap}, in #{seconds.round(1)} s"
puts 'gespeichert in result.png' + (mode == 'random' ? '' : ' und tiles.png')
