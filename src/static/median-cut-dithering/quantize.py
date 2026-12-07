# Median Cut und Dithering, nach Paul Heckbert, »Color Image Quantization for
# Frame Buffer Display« (SIGGRAPH 1982).
#
# Eine Farbe ist eine Liste [r, g, b] mit Werten von 0 bis 255, zum Beispiel
# [255, 128, 0] für Orange. Ein Bild ist eine Liste von Farben, Zeile für
# Zeile. run.py ruft diese Funktionen auf und speichert, was herauskommt.


def distance(a, b):
    pass


def nearest(color, palette):
    pass


def redraw(pixels, palette):
    pass


def coarse(color):
    pass


def popularity(pixels, k):
    pass


def longest_side(colors):
    pass


def split(colors):
    pass


def average(colors):
    pass


def median_cut(pixels, k):
    pass


def dither(pixels, width, palette):
    pass
