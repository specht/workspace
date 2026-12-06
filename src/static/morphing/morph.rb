# Ein Gesicht wird ein anderes: die Vorlage, nach Thaddeus Beier
# und Shawn Neely, »Feature-Based Image Metamorphosis« (SIGGRAPH 1992).
# Ein Punkt ist ein Array [x, y] in Pixeln, x nach rechts, y nach unten;
# eine Linie ein Array [P, Q] aus zwei Punkten; eine Farbe [r, g, b].

# Gegeben: Rechnen mit Vektoren
def add(a, b) = [a[0] + b[0], a[1] + b[1]]
def sub(a, b) = [a[0] - b[0], a[1] - b[1]]
def scale(v, s) = [v[0] * s, v[1] * s]
def dot(a, b) = a[0] * b[0] + a[1] * b[1]
def length(v) = Math.hypot(v[0], v[1])

# senkrecht zu v und gleich lang, bei Beier und Neely »Perpendicular«
def perpendicular(v) = [-v[1], v[0]]

# Ab hier schreibst du.

def uv(x, p, q)
end

def source_point(u, v, p2, q2)
end

def distance_to_line(x, p, q)
end

def weight(line_length, dist, a, b, p)
end

def warp_point(x, dst, src, a, b, p)
end

def interpolate_lines(lines0, lines1, t)
end

def blend(c0, c1, t)
end
