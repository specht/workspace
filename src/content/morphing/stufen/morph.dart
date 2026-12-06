// Ein Gesicht wird ein anderes: alle Funktionen fertig, nach Thaddeus Beier
// und Shawn Neely, »Feature-Based Image Metamorphosis« (SIGGRAPH 1992).
// Ein Punkt ist eine Liste [x, y] in Pixeln, x nach rechts, y nach unten;
// eine Linie eine Liste [P, Q] aus zwei Punkten; eine Farbe [r, g, b].
import 'dart:math';

// Gegeben: Rechnen mit Vektoren
List<double> add(List<num> a, List<num> b) => [a[0] + b[0] + 0.0, a[1] + b[1] + 0.0];
List<double> sub(List<num> a, List<num> b) => [a[0] - b[0] + 0.0, a[1] - b[1] + 0.0];
List<double> scale(List<num> v, num s) => [v[0] * s + 0.0, v[1] * s + 0.0];
double dot(List<num> a, List<num> b) => a[0] * b[0] + a[1] * b[1] + 0.0;
double length(List<num> v) => sqrt(v[0] * v[0] + v[1] * v[1]);

// senkrecht zu v und gleich lang, bei Beier und Neely »Perpendicular«
List<double> perpendicular(List<num> v) => [-v[1] + 0.0, v[0] + 0.0];

// Ab hier schreibst du.

// Gleichung (1) und (2): wie weit entlang der Linie PQ, wie weit daneben
List<double> uv(List<num> x, List<num> p, List<num> q) {
  final d = sub(q, p);
  final u = dot(sub(x, p), d) / dot(d, d);
  final v = dot(sub(x, p), perpendicular(d)) / length(d);
  return [u, v];
}

// Gleichung (3): der Punkt zu u und v an der Linie P'Q'
List<double> sourcePoint(num u, num v, List<num> p2, List<num> q2) {
  final d = sub(q2, p2);
  return add(add(p2, scale(d, u)), scale(perpendicular(d), v / length(d)));
}

// der kürzeste Abstand von x zur Strecke PQ (die Fußnote des Papers)
double distanceToLine(List<num> x, List<num> p, List<num> q) {
  final c = uv(x, p, q);
  if (c[0] < 0) return length(sub(x, p));
  if (c[0] > 1) return length(sub(x, q));
  return c[1].abs();
}

// Gleichung (4)
double weight(num lineLength, num dist, num a, num b, num p) {
  return pow(pow(lineLength, p) / (a + dist), b).toDouble();
}

// der Pseudocode für mehrere Linien: wohin im Quellbild gehört x?
List<double> warpPoint(List<num> x, List<List<List<num>>> dst, List<List<List<num>>> src, num a, num b, num p) {
  var dsum = [0.0, 0.0];
  var weightsum = 0.0;
  for (var i = 0; i < dst.length; i++) {
    final pd = dst[i][0], qd = dst[i][1], ps = src[i][0], qs = src[i][1];
    final c = uv(x, pd, qd);
    final xs = sourcePoint(c[0], c[1], ps, qs);
    final w = weight(length(sub(qd, pd)), distanceToLine(x, pd, qd), a, b, p);
    dsum = add(dsum, scale(sub(xs, x), w));
    weightsum += w;
  }
  return add(x, scale(dsum, 1 / weightsum));
}

// die Linien zum Zeitpunkt t: jeder Endpunkt geradlinig von lines0 nach lines1
List<List<List<double>>> interpolateLines(List<List<List<num>>> lines0, List<List<List<num>>> lines1, num t) {
  return [
    for (var i = 0; i < lines0.length; i++)
      [add(lines0[i][0], scale(sub(lines1[i][0], lines0[i][0]), t)), add(lines0[i][1], scale(sub(lines1[i][1], lines0[i][1]), t))]
  ];
}

// zwei Farben mischen, bei t = 0 ganz c0, bei t = 1 ganz c1
List<double> blend(List<num> c0, List<num> c1, num t) {
  return [for (var k = 0; k < 3; k++) c0[k] + (c1[k] - c0[k]) * t + 0.0];
}

// Üben und knobeln: die zweite Art des Papers, Linien zu bewegen: Mitte,
// Richtung und Länge, jede für sich gemischt
List<List<double>> interpolateLinePolar(List<List<num>> line0, List<List<num>> line1, num t) {
  final c0 = scale(add(line0[0], line0[1]), 0.5), c1 = scale(add(line1[0], line1[1]), 0.5);
  final d0 = sub(line0[1], line0[0]), d1 = sub(line1[1], line1[0]);
  final a0 = atan2(d0[1], d0[0]), a1 = atan2(d1[1], d1[0]);
  final angle = a0 + (a1 - a0) * t;
  final half = (length(d0) + (length(d1) - length(d0)) * t) / 2;
  final c = add(c0, scale(sub(c1, c0), t));
  final offset = [cos(angle) * half, sin(angle) * half];
  return [sub(c, offset), add(c, offset)];
}
