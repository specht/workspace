# Zeigt, was deine Funktionen in morph.rb aus den beiden Gesichtern machen.
# Hier musst du nichts ändern. Aufruf, zum Beispiel:
#
#   ruby run.rb morph 0.5
#
# fade (nur überblenden), warp (nur das erste Gesicht verbiegen) oder morph,
# dann t von 0 bis 1. Das Bild steht danach in result.png. Damit es nicht zu
# lange dauert, rechnet run.rb mit 128 × 128 Pixeln statt 256 × 256.
require 'chunky_png'
require 'json'
require_relative 'morph'

A, B, P = 1.0, 2.0, 0.5
SIZE = 128
mode, t = ARGV[0], ARGV[1].to_f
abort 'Aufruf: ruby run.rb morph 0.5 (oder fade, warp)' unless %w[fade warp morph].include?(mode) && ARGV[1]

def load_face(file)
    image = ChunkyPNG::Image.from_file(file).resample_bilinear(SIZE, SIZE)
    image.pixels.map { |c| [ChunkyPNG::Color.r(c), ChunkyPNG::Color.g(c), ChunkyPNG::Color.b(c)] }
end

face_a, face_b = load_face('face-a.png'), load_face('face-b.png')
lines = JSON.parse(File.read('lines.json'))
f = SIZE / 256.0
lines_a = lines['a'].map { |l| l.map { |pt| pt.map { |v| v * f } } }
lines_b = lines['b'].map { |l| l.map { |pt| pt.map { |v| v * f } } }
lines_t = interpolate_lines(lines_a, lines_b, t)
sample = ->(face, pt) { face[pt[1].round.clamp(0, SIZE - 1) * SIZE + pt[0].round.clamp(0, SIZE - 1)] }

started = Time.now
out = ChunkyPNG::Image.new(SIZE, SIZE)
SIZE.times do |y|
    SIZE.times do |x|
        c = case mode
            when 'fade' then blend(face_a[y * SIZE + x], face_b[y * SIZE + x], t)
            when 'warp' then sample.(face_a, warp_point([x, y], lines_t, lines_a, A, B, P))
            else blend(sample.(face_a, warp_point([x, y], lines_t, lines_a, A, B, P)),
                       sample.(face_b, warp_point([x, y], lines_t, lines_b, A, B, P)), t)
            end
        abort "Für das Pixel (#{x}, #{y}) kommt keine Farbe heraus." unless c.is_a?(Array) && c.size == 3
        out[x, y] = ChunkyPNG::Color.rgb(*c.map { |v| v.round.clamp(0, 255) })
    end
end
out.save('result.png')
puts "#{mode} bei t = #{t} in #{(Time.now - started).round(1)} s, gespeichert in result.png"
