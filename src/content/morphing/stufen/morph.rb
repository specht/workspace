# Ein Gesicht wird ein anderes: alle Funktionen fertig, nach Thaddeus Beier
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

# Gleichung (1) und (2): wie weit entlang der Linie PQ, wie weit daneben
def uv(x, p, q)
    d = sub(q, p)
    u = dot(sub(x, p), d).to_f / dot(d, d)
    v = dot(sub(x, p), perpendicular(d)) / length(d)
    [u, v]
end

# Gleichung (3): der Punkt zu u und v an der Linie P'Q'
def source_point(u, v, p2, q2)
    d = sub(q2, p2)
    add(add(p2, scale(d, u)), scale(perpendicular(d), v / length(d)))
end

# der kürzeste Abstand von x zur Strecke PQ (die Fußnote des Papers)
def distance_to_line(x, p, q)
    u, v = uv(x, p, q)
    return length(sub(x, p)) if u < 0
    return length(sub(x, q)) if u > 1

    v.abs
end

# Gleichung (4)
def weight(line_length, dist, a, b, p)
    (line_length**p / (a + dist))**b
end

# der Pseudocode für mehrere Linien: wohin im Quellbild gehört x?
def warp_point(x, dst, src, a, b, p)
    dsum = [0.0, 0.0]
    weightsum = 0.0
    dst.zip(src).each do |(pd, qd), (ps, qs)|
        u, v = uv(x, pd, qd)
        xs = source_point(u, v, ps, qs)
        w = weight(length(sub(qd, pd)), distance_to_line(x, pd, qd), a, b, p)
        dsum = add(dsum, scale(sub(xs, x), w))
        weightsum += w
    end
    add(x, scale(dsum, 1 / weightsum))
end

# die Linien zum Zeitpunkt t: jeder Endpunkt geradlinig von lines0 nach lines1
def interpolate_lines(lines0, lines1, t)
    lines0.zip(lines1).map do |(p0, q0), (p1, q1)|
        [add(p0, scale(sub(p1, p0), t)), add(q0, scale(sub(q1, q0), t))]
    end
end

# zwei Farben mischen, bei t = 0 ganz c0, bei t = 1 ganz c1
def blend(c0, c1, t)
    (0..2).map { |k| c0[k] + (c1[k] - c0[k]) * t }
end

# Üben und knobeln: die zweite Art des Papers, Linien zu bewegen: Mitte,
# Richtung und Länge, jede für sich gemischt
def interpolate_line_polar(line0, line1, t)
    (p0, q0), (p1, q1) = line0, line1
    c0 = scale(add(p0, q0), 0.5)
    c1 = scale(add(p1, q1), 0.5)
    d0 = sub(q0, p0)
    d1 = sub(q1, p1)
    a0 = Math.atan2(d0[1], d0[0])
    a1 = Math.atan2(d1[1], d1[0])
    angle = a0 + (a1 - a0) * t
    half = (length(d0) + (length(d1) - length(d0)) * t) / 2
    c = add(c0, scale(sub(c1, c0), t))
    offset = [Math.cos(angle) * half, Math.sin(angle) * half]
    [sub(c, offset), add(c, offset)]
end
