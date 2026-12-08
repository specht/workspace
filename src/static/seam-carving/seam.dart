// Seam Carving: alle Funktionen fertig, nach Shai Avidan und Ariel Shamir,
// »Seam Carving for Content-Aware Image Resizing« (SIGGRAPH 2007).
// Eine Farbe ist eine Liste [r, g, b] mit Werten von 0 bis 255, ein Bild eine
// Liste von Zeilen, jede Zeile eine Liste von Farben: bild[y][x] ist das Pixel
// in Zeile y und Spalte x. Eine Naht ist eine Liste mit einer Spalte für jede
// Zeile, von oben nach unten.
import 'dart:math';

typedef Color = List<int>;
typedef Picture = List<List<Color>>;
typedef Grid = List<List<int>>;
typedef Mask = List<List<bool>>;

// Gegeben: wie verschieden zwei Farben sind, die Unterschiede der drei Kanäle
// als Beträge zusammengezählt.
int difference(Color a, Color b) => (a[0] - b[0]).abs() + (a[1] - b[1]).abs() + (a[2] - b[2]).abs();

// Gegeben: eine Maske, true in einem Rechteck von left bis right und von top bis
// bottom (jeweils mit dem Rand), sonst false.
Mask box(int width, int height, int left, int top, int right, int bottom) => List.generate(
    height, (y) => List.generate(width, (x) => left <= x && x <= right && top <= y && y <= bottom));

const remove = -1000000;    // die Energie der Pixel, die verschwinden sollen

// Ab hier schreibst du. Jede Funktion wirft noch einen Fehler; ersetze
// die Zeile durch deinen Code.

Grid energy(Picture picture) {
  throw UnimplementedError();
}

Picture removeColumns(Picture picture, int k) {
  throw UnimplementedError();
}

Picture removePixels(Picture picture, int k) {
  throw UnimplementedError();
}

Grid cumulative(Grid e) {
  throw UnimplementedError();
}

List<int> seam(Grid m) {
  throw UnimplementedError();
}

List<List<T>> removeSeam<T>(List<List<T>> grid, List<int> path) {
  throw UnimplementedError();
}

Picture carve(Picture picture, int k) {
  throw UnimplementedError();
}

List<List<T>> transpose<T>(List<List<T>> grid) {
  throw UnimplementedError();
}

Picture carveHeight(Picture picture, int k) {
  throw UnimplementedError();
}

Picture removeObject(Picture picture, Mask mask) {
  throw UnimplementedError();
}

List<List<int>> firstSeams(Picture picture, int k) {
  throw UnimplementedError();
}

Picture widen(Picture picture, int k) {
  throw UnimplementedError();
}

Grid indexMap(Picture picture, int k) {
  throw UnimplementedError();
}

Picture resize(Picture picture, Grid v, int width) {
  throw UnimplementedError();
}

List<int> costs(Picture picture, int y, int x) {
  throw UnimplementedError();
}

Grid cumulativeForward(Picture picture) {
  throw UnimplementedError();
}

List<int> seamForward(Picture picture, Grid m) {
  throw UnimplementedError();
}

Picture carveForward(Picture picture, int k) {
  throw UnimplementedError();
}
