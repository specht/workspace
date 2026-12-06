// Ein Gesicht wird ein anderes: die Vorlage, nach Thaddeus Beier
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

function uv(x, p, q) {
}

function sourcePoint(u, v, p2, q2) {
}

function distanceToLine(x, p, q) {
}

function weight(lineLength, dist, a, b, p) {
}

function warpPoint(x, dst, src, a, b, p) {
}

function interpolateLines(lines0, lines1, t) {
}

function blend(c0, c1, t) {
}
