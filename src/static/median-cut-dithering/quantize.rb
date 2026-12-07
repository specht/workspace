# Median Cut und Dithering, nach Paul Heckbert, »Color Image Quantization for
# Frame Buffer Display« (SIGGRAPH 1982).
#
# Eine Farbe ist ein Array [r, g, b] mit Werten von 0 bis 255, zum Beispiel
# [255, 128, 0] für Orange. Ein Bild ist eine Liste von Farben, Zeile für
# Zeile. run.rb ruft diese Funktionen auf und speichert, was herauskommt.

def distance(a, b)
end

def nearest(color, palette)
end

def redraw(pixels, palette)
end

def coarse(color)
end

def popularity(pixels, k)
end

def longest_side(colors)
end

def split(colors)
end

def average(colors)
end

def median_cut(pixels, k)
end

def dither(pixels, width, palette)
end
