# Zeigt, was deine Funktionen in tracing.rb zeichnen. Hier musst du nichts
# ändern. Aufruf, zum Beispiel:
#
#   ruby run.rb depth scene
#
# Erst, was gezeichnet wird: depth (je weiter weg, desto dunkler), normals (die
# Normale als Farbe), light (Licht und Schatten), steps (die Zahl der
# Schritte: blau wenige, grün mehr, rot sehr viele) oder soft (weiche
# Schatten, Üben und knobeln). Dann die Szene: scene, carved, blended oder
# lava. Das Bild steht danach in result.png, 160 × 120 Pixel.
require 'chunky_png'
require_relative 'tracing'

W, H = 160, 120
EYE = [0, 1.6, -4]
MODES = %w[depth normals light steps soft].freeze
SCENES = %w[scene carved blended lava].freeze
mode = ARGV[0] || 'depth'
name = ARGV[1] || 'scene'
unless MODES.include?(mode) && SCENES.include?(name)
    abort "Aufruf: ruby run.rb depth scene (statt depth: #{MODES.join(', ')}; statt scene: #{SCENES.join(', ')})"
end
distance = method(name.to_sym)

def ray(i, j)
    u = (2 * (i + 0.5) / W - 1) * W / H.to_f
    v = 1 - 2 * (j + 0.5) / H
    normalize([u, v - 0.25, 1.6])
end

def number?(v) = v.is_a?(Numeric)

# wie Harts »work image«: blau bis 10 Schritte, grün um 50, rot ab 100
def ramp(n)
    stops = [[0, [30, 60, 200]], [10, [40, 110, 230]], [50, [40, 190, 80]], [100, [230, 40, 30]]]
    stops.each_cons(2) do |(a, ca), (b, cb)|
        next unless n <= b
        s = (n - a) / (b - a).to_f
        return ca.zip(cb).map { |x, y| (x + (y - x) * s).round }
    end
    stops.last[1]
end

SKY = [172, 196, 222].freeze
started = Time.now
out = ChunkyPNG::Image.new(W, H)
hits = 0
H.times do |j|
    W.times do |i|
        d = ray(i, j)
        if mode == 'steps'
            n = steps(EYE, d, distance)
            abort 'steps gibt noch keine ganze Zahl zurück.' unless n.is_a?(Integer)
            out[i, j] = ChunkyPNG::Color.rgb(*ramp(n))
            next
        end
        t = trace(EYE, d, distance)
        abort 'trace gibt noch keine Zahl zurück (und auch nicht nil).' unless t.nil? || number?(t)
        if t.nil?
            out[i, j] = ChunkyPNG::Color.rgb(*(%w[depth normals].include?(mode) ? [24, 28, 40] : SKY))
            next
        end
        hits += 1
        p = add(EYE, scale(d, t))
        if mode == 'depth'
            g = (250 * [0.08, 1 - t / 12].max).round
            out[i, j] = ChunkyPNG::Color.rgb(g, g, g)
            next
        end
        n = normal(p, distance)
        abort 'normal gibt noch keinen Vektor [x, y, z] zurück.' unless n.is_a?(Array) && n.size == 3 && n.all? { |x| number?(x) }
        if mode == 'normals'
            out[i, j] = ChunkyPNG::Color.rgb(*n.map { |x| (127.5 + 127.5 * x).round.clamp(0, 255) })
            next
        end
        if mode == 'light'
            b = light(p, n, distance)
            abort 'light gibt noch keine Zahl zurück.' unless number?(b)
        else
            s = soft_shadow(add(p, scale(n, 0.01)), 4, distance)
            abort 'soft_shadow gibt noch keine Zahl zurück.' unless number?(s)
            b = 0.2 + 0.8 * [0, dot(n, LIGHT)].max * s
        end
        out[i, j] = ChunkyPNG::Color.rgb(*[1, 0.96, 0.9].map { |c| (255 * b.clamp(0, 1) * c).round })
    end
end
out.resample_nearest_neighbor(W * 2, H * 2).save('result.png')
note = hits.positive? || mode == 'steps' ? '' : ' Kein Strahl trifft etwas: Gibt trace schon ein t zurück?'
puts "#{mode} von #{name} in #{(Time.now - started).round(1)} s, gespeichert in result.png.#{note}"
