# Zeigt, was deine Funktionen in quantize.rb aus einem Foto machen. Hier
# musst du nichts ändern. Aufruf, zum Beispiel:
#
#   ruby run.rb street.png median_cut 16 dither
#
# Foto: street.png oder aurora.png; Palette: fixed, popularity oder
# median_cut; dann die Zahl der Farben und, wenn du willst, dither.
# Das Ergebnis steht danach in result.png. Damit es schneller geht, wird das
# Foto vorher auf 500 Pixel Breite verkleinert.
require 'chunky_png'
require_relative 'quantize'

FIXED = [[0, 0, 0], [255, 0, 0], [0, 255, 0], [0, 0, 255],
         [255, 255, 0], [255, 0, 255], [0, 255, 255], [255, 255, 255]].freeze

file, method, k, with_dither = ARGV
abort 'Aufruf: ruby run.rb street.png median_cut 16 [dither]' unless file && method
k = (k || 16).to_i
image = ChunkyPNG::Image.from_file(file)
image = image.resample_bilinear(500, (image.height * 500.0 / image.width).round) if image.width > 500
pixels = image.pixels.map { |p| [ChunkyPNG::Color.r(p), ChunkyPNG::Color.g(p), ChunkyPNG::Color.b(p)] }

started = Time.now
palette = case method
          when 'fixed' then FIXED
          when 'popularity' then popularity(pixels, k)
          when 'median_cut' then median_cut(pixels, k)
          else abort "Unbekannte Palette: #{method}"
          end
abort "#{method} gibt noch keine Liste von Farben zurück." unless palette.is_a?(Array) && !palette.empty?
result = with_dither == 'dither' ? dither(pixels, image.width, palette) : redraw(pixels, palette)
abort 'Es kommt noch nicht für jedes Pixel eine Farbe heraus.' unless result.is_a?(Array) && result.size == pixels.size
seconds = Time.now - started

out = ChunkyPNG::Image.new(image.width, image.height)
result.each_with_index do |c, i|
    out.pixels[i] = ChunkyPNG::Color.rgb(*c.map { |v| v.round.clamp(0, 255) })
end
out.save('result.png')
puts "#{palette.size} Farben: #{palette.map { |c| c.map(&:round).inspect }.join(' ')}"
puts "#{pixels.size} Pixel in #{seconds.round(1)} s, gespeichert in result.png"
