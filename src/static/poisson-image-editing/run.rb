# Zeigt, was deine Funktionen in poisson.rb aus einem Bild machen. Hier musst
# du nichts ändern. Aufruf, zum Beispiel:
#
#   ruby run.rb moon
#
# Möglich sind moon und floe (fill), water und balloon (clone), paste (der
# Ballon nur hineinkopiert), text (clone) und mixed (clone_mixed), decolor,
# repeat (die Kaffeebohnen nur zwei mal zwei nebeneinander) und tile (tileable).
# Das Ergebnis steht danach in result.png.
require 'chunky_png'
require_relative 'poisson'

SCENES = 'moon, floe, water, paste, balloon, text, mixed, decolor, repeat und tile'.freeze

def load(name)
    photo = ChunkyPNG::Image.from_file(name)
    Array.new(photo.height) do |y|
        Array.new(photo.width) do |x|
            p = photo[x, y]
            [ChunkyPNG::Color.r(p), ChunkyPNG::Color.g(p), ChunkyPNG::Color.b(p)]
        end
    end
end

def balloon_scene
    lake = load('lake.png')
    balloon = load('hot-air-balloon.png')
    src = lake.map(&:dup)
    60.times { |i| 60.times { |j| src[8 + i][230 + j] = balloon[i][j] } }
    [lake, src, ellipse(320, 200, 260, 39, 24, 27)]
end

def repeat(rows)
    height = rows.size
    width = rows[0].size
    Array.new(2 * height) { |y| Array.new(2 * width) { |x| rows[y % height][x % width] } }
end

scene = ARGV[0]
abort "Aufruf: ruby run.rb moon\nMöglich sind #{SCENES}." unless scene
started = Time.now
result = case scene
         when 'moon' then fill(load('balloon.png'), ellipse(224, 175, 177, 45, 18, 18))
         when 'floe' then fill(load('lake.png'), ellipse(320, 200, 175, 121, 30, 9))
         when 'water'
             lake = load('lake.png')
             beside = lake.map { |row| Array.new(row.size) { |x| row[[0, x - 50].max] } }
             clone(lake, beside, ellipse(320, 200, 175, 121, 30, 9))
         when 'paste'
             lake, src, mask = balloon_scene
             Array.new(200) { |y| Array.new(320) { |x| mask[y][x] ? src[y][x] : lake[y][x] } }
         when 'balloon' then clone(*balloon_scene)
         when 'text' then clone(load('bricks.png'), load('text.png'), box(240, 160, 24, 56, 215, 103))
         when 'mixed' then clone_mixed(load('bricks.png'), load('text.png'), box(240, 160, 24, 56, 215, 103))
         when 'decolor' then decolor(load('phone-box.png'), ellipse(224, 168, 112, 84, 34, 80))
         when 'repeat' then repeat(load('coffee.png'))
         when 'tile'
             tile = tileable(load('coffee.png'))
             tile.is_a?(Array) && tile[0].is_a?(Array) ? repeat(tile) : tile
         else abort "Unbekannt: #{scene}. Möglich sind #{SCENES}."
         end
unless result.is_a?(Array) && result[0].is_a?(Array)
    abort "Für #{scene} gibt deine Funktion noch kein Bild zurück, kein Array von Zeilen."
end
seconds = Time.now - started

out = ChunkyPNG::Image.new(result[0].size, result.size)
result.each_with_index do |row, y|
    row.each_with_index { |c, x| out[x, y] = ChunkyPNG::Color.rgb(*c.map { |v| v.round.clamp(0, 255) }) }
end
out.save('result.png')
puts "#{out.width} × #{out.height} Pixel in #{seconds.round(1)} s, gespeichert in result.png"
