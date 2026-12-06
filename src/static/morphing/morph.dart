// Ein Gesicht wird ein anderes: die Vorlage, nach Thaddeus Beier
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

// Ab hier schreibst du. Jede Funktion wirft noch einen Fehler; ersetze
// die Zeile durch deinen Code.

List<double> uv(List<num> x, List<num> p, List<num> q) {
  throw UnimplementedError();
}

List<double> sourcePoint(num u, num v, List<num> p2, List<num> q2) {
  throw UnimplementedError();
}

double distanceToLine(List<num> x, List<num> p, List<num> q) {
  throw UnimplementedError();
}

double weight(num lineLength, num dist, num a, num b, num p) {
  throw UnimplementedError();
}

List<double> warpPoint(List<num> x, List<List<List<num>>> dst, List<List<List<num>>> src, num a, num b, num p) {
  throw UnimplementedError();
}

List<List<List<double>>> interpolateLines(List<List<List<num>>> lines0, List<List<List<num>>> lines1, num t) {
  throw UnimplementedError();
}

List<double> blend(List<num> c0, List<num> c1, num t) {
  throw UnimplementedError();
}
