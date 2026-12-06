# Ein Gesicht wird ein anderes: die Vorlage, nach Thaddeus Beier
# und Shawn Neely, »Feature-Based Image Metamorphosis« (SIGGRAPH 1992).
# Ein Punkt ist eine Liste [x, y] in Pixeln, x nach rechts, y nach unten;
# eine Linie eine Liste [P, Q] aus zwei Punkten; eine Farbe [r, g, b].
import math


# Gegeben: Rechnen mit Vektoren
def add(a, b):
    return [a[0] + b[0], a[1] + b[1]]


def sub(a, b):
    return [a[0] - b[0], a[1] - b[1]]


def scale(v, s):
    return [v[0] * s, v[1] * s]


def dot(a, b):
    return a[0] * b[0] + a[1] * b[1]


def length(v):
    return math.hypot(v[0], v[1])


# senkrecht zu v und gleich lang, bei Beier und Neely »Perpendicular«
def perpendicular(v):
    return [-v[1], v[0]]


# Ab hier schreibst du.


def uv(x, p, q):
    pass


def source_point(u, v, p2, q2):
    pass


def distance_to_line(x, p, q):
    pass


def weight(line_length, dist, a, b, p):
    pass


def warp_point(x, dst, src, a, b, p):
    pass


def interpolate_lines(lines0, lines1, t):
    pass


def blend(c0, c1, t):
    pass
