// Ein Gesicht wird ein anderes: alle Funktionen fertig, nach Thaddeus Beier
// und Shawn Neely, »Feature-Based Image Metamorphosis« (SIGGRAPH 1992).
// Ein Punkt ist ein Array [x, y] in Pixeln, x nach rechts, y nach unten;
// eine Linie ein Array [P, Q] aus zwei Punkten; eine Farbe [r, g, b].

// Gegeben: Rechnen mit Vektoren
function add(a, b) { return [a[0] + b[0], a[1] + b[1]]; }
function sub(a, b) { return [a[0] - b[0], a[1] - b[1]]; }
function scale(v, s) { return [v[0] * s, v[1] * s]; }
function dot(a, b) { return a[0] * b[0] + a[1] * b[1]; }
function length(v) { return Math.hypot(v[0], v[1]); }

// senkrecht zu v und gleich lang, bei Beier und Neely »Perpendicular«
function perpendicular(v) { return [-v[1], v[0]]; }

// Ab hier schreibst du.

// Gleichung (1) und (2): wie weit entlang der Linie PQ, wie weit daneben
function uv(x, p, q) {
    const d = sub(q, p);
    const u = dot(sub(x, p), d) / dot(d, d);
    const v = dot(sub(x, p), perpendicular(d)) / length(d);
    return [u, v];
}

// Gleichung (3): der Punkt zu u und v an der Linie P'Q'
function sourcePoint(u, v, p2, q2) {
    const d = sub(q2, p2);
    return add(add(p2, scale(d, u)), scale(perpendicular(d), v / length(d)));
}

// der kürzeste Abstand von x zur Strecke PQ (die Fußnote des Papers)
function distanceToLine(x, p, q) {
    const [u, v] = uv(x, p, q);
    if (u < 0) return length(sub(x, p));
    if (u > 1) return length(sub(x, q));
    return Math.abs(v);
}

// Gleichung (4)
function weight(lineLength, dist, a, b, p) {
    return (lineLength ** p / (a + dist)) ** b;
}

// der Pseudocode für mehrere Linien: wohin im Quellbild gehört x?
function warpPoint(x, dst, src, a, b, p) {
    let dsum = [0, 0], weightsum = 0;
    for (let i = 0; i < dst.length; i++) {
        const [pd, qd] = dst[i], [ps, qs] = src[i];
        const [u, v] = uv(x, pd, qd);
        const xs = sourcePoint(u, v, ps, qs);
        const w = weight(length(sub(qd, pd)), distanceToLine(x, pd, qd), a, b, p);
        dsum = add(dsum, scale(sub(xs, x), w));
        weightsum += w;
    }
    return add(x, scale(dsum, 1 / weightsum));
}

// die Linien zum Zeitpunkt t: jeder Endpunkt geradlinig von lines0 nach lines1
function interpolateLines(lines0, lines1, t) {
    return lines0.map(([p0, q0], i) => {
        const [p1, q1] = lines1[i];
        return [add(p0, scale(sub(p1, p0), t)), add(q0, scale(sub(q1, q0), t))];
    });
}

// zwei Farben mischen, bei t = 0 ganz c0, bei t = 1 ganz c1
function blend(c0, c1, t) {
    return [0, 1, 2].map((k) => c0[k] + (c1[k] - c0[k]) * t);
}

// Üben und knobeln: die zweite Art des Papers, Linien zu bewegen: Mitte,
// Richtung und Länge, jede für sich gemischt
function interpolateLinePolar(line0, line1, t) {
    const [p0, q0] = line0, [p1, q1] = line1;
    const c0 = scale(add(p0, q0), 0.5), c1 = scale(add(p1, q1), 0.5);
    const d0 = sub(q0, p0), d1 = sub(q1, p1);
    const a0 = Math.atan2(d0[1], d0[0]), a1 = Math.atan2(d1[1], d1[0]);
    const angle = a0 + (a1 - a0) * t;
    const half = (length(d0) + (length(d1) - length(d0)) * t) / 2;
    const c = add(c0, scale(sub(c1, c0), t));
    const offset = [Math.cos(angle) * half, Math.sin(angle) * half];
    return [sub(c, offset), add(c, offset)];
}
