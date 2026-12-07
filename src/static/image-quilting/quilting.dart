// Image Quilting: alle Funktionen fertig, nach Alexei A. Efros und William T.
// Freeman, »Image Quilting for Texture Synthesis and Transfer« (SIGGRAPH 2001).
// Eine Farbe ist eine Liste [r, g, b] mit Werten von 0 bis 255, ein Bild eine
// Liste von Zeilen, jede Zeile eine Liste von Farben: bild[y][x] ist das Pixel
// in Zeile y und Spalte x.
import 'dart:math';

typedef Color = List<int>;
typedef Picture = List<List<Color>>;

// Gegeben: ein Zufall, der in jeder Sprache dieselben Zahlen liefert.
int _state = 1;

void seed(int n) {
  _state = n % 2147483647;
  if (_state == 0) _state = 1;
}

T pick<T>(List<T> items) {
  _state = _state * 48271 % 2147483647;
  return items[_state % items.length];
}

// Gegeben: ein schwarzes Bild, ein Block ins Bild kopiert, die Ecken der
// Blöcke im Beispiel, die infrage kommen (alle stride Pixel einer).
Picture blank(int height, int width) =>
    List.generate(height, (_) => List.generate(width, (_) => [0, 0, 0]));

void paste(Picture out, int y, int x, Picture candidate) {
  for (var i = 0; i < candidate.length; i++) {
    for (var j = 0; j < candidate.length; j++) {
      out[y + i][x + j] = candidate[i][j];
    }
  }
}

List<List<int>> positions(Picture sample, int size, int stride) => [
      for (var y = 0; y + size <= sample.length; y += stride)
        for (var x = 0; x + size <= sample[0].length; x += stride) [y, x]
    ];

const tolerance = 0.1;
const stride = 2;

// Ab hier schreibst du. Jede Funktion wirft noch einen Fehler; ersetze
// die Zeile durch deinen Code.

Picture block(Picture image, int y, int x, int size) {
  throw UnimplementedError();
}

int difference(Color a, Color b) {
  throw UnimplementedError();
}

int overlapError(Picture out, int y, int x, Picture candidate, int overlap) {
  throw UnimplementedError();
}

List<int> choose(List<int> errors, double tolerance) {
  throw UnimplementedError();
}

List<List<int>> cumulative(List<List<int>> e) {
  throw UnimplementedError();
}

List<int> cut(List<List<int>> big) {
  throw UnimplementedError();
}

void pasteCut(Picture out, int y, int x, Picture candidate, int overlap) {
  throw UnimplementedError();
}

Picture quilt(Picture sample, int size, int overlap, int columns, int rows) {
  throw UnimplementedError();
}

int wrappedError(Picture out, int y, int x, Picture candidate, int overlap) {
  throw UnimplementedError();
}

void pasteSeamless(Picture out, int y, int x, Picture candidate, int overlap) {
  throw UnimplementedError();
}

Picture quiltSeamless(Picture sample, int size, int overlap, int columns, int rows) {
  throw UnimplementedError();
}
