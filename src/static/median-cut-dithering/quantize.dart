// Median Cut und Dithering, nach Paul Heckbert, »Color Image Quantization for
// Frame Buffer Display« (SIGGRAPH 1982).
//
// Eine Farbe ist eine Liste [r, g, b] mit Werten von 0 bis 255, zum Beispiel
// [255, 128, 0] für Orange. Ein Bild ist eine Liste von Farben, Zeile für
// Zeile. run.dart ruft diese Funktionen auf und speichert, was herauskommt.
//
// Jede Funktion wirft noch einen Fehler; ersetze die Zeile durch deinen Code.

num distance(List<num> a, List<num> b) {
  throw UnimplementedError();
}

List<int> nearest(List<num> color, List<List<int>> palette) {
  throw UnimplementedError();
}

List<List<int>> redraw(List<List<int>> pixels, List<List<int>> palette) {
  throw UnimplementedError();
}

List<int> coarse(List<int> color) {
  throw UnimplementedError();
}

List<List<int>> popularity(List<List<int>> pixels, int k) {
  throw UnimplementedError();
}

int longestSide(List<List<int>> colors) {
  throw UnimplementedError();
}

List<List<List<int>>> split(List<List<int>> colors) {
  throw UnimplementedError();
}

List<int> average(List<List<int>> colors) {
  throw UnimplementedError();
}

List<List<int>> medianCut(List<List<int>> pixels, int k) {
  throw UnimplementedError();
}

List<List<int>> dither(List<List<int>> pixels, int width, List<List<int>> palette) {
  throw UnimplementedError();
}
