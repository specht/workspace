# Zeigt, was deine Funktionen in textures.rb zeichnen. Hier musst du nichts
# ändern. Aufruf, zum Beispiel:
#
#   ruby run.rb marble
#
# noise, fractal, turbulence, boring_marble, marble, clouds oder corona.
# Das Bild zeigt x und y von 0 bis 6, 300 × 300 Pixel, und steht danach in
# result.png.
require 'chunky_png'
require_relative 'textures'

SIZE = 300
texture = ARGV[0] or abort 'Aufruf: ruby run.rb marble (oder noise, fractal, turbulence, boring_marble, clouds, corona)'
pixel = 6.0 / SIZE
gray = ->(v) { [v * 255] * 3 }
color = case texture
        when 'noise' then ->(x, y) { gray.(0.5 + 0.5 * noise(x, y)) }
        when 'fractal' then ->(x, y) { gray.(0.5 + 0.5 * fractal(x, y, 6)) }
        when 'turbulence' then ->(x, y) { gray.(turbulence(x, y, pixel)) }
        when 'boring_marble' then ->(x, y) { boring_marble(x, y) }
        when 'marble' then ->(x, y) { marble(x, y, pixel) }
        when 'clouds' then ->(x, y) { clouds(x, y, pixel) }
        when 'corona' then ->(x, y) { corona(x, y, pixel) }
        else abort "Unbekannte Textur: #{texture}"
        end
started = Time.now
image = ChunkyPNG::Image.new(SIZE, SIZE)
SIZE.times do |py|
    SIZE.times do |px|
        c = color.(px * pixel, py * pixel)
        abort "#{texture} gibt für (#{px * pixel}, #{py * pixel}) keine Farbe zurück." unless c.is_a?(Array) && c.size == 3 && c.all?(Numeric)
        image[px, py] = ChunkyPNG::Color.rgb(*c.map { |v| v.round.clamp(0, 255) })
    end
end
image.save('result.png')
puts "#{texture} in #{(Time.now - started).round(1)} s, gespeichert in result.png"
