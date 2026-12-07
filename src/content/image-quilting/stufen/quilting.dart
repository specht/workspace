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

// Ab hier schreibst du.

Picture block(Picture image, int y, int x, int size) =>
    [for (final row in image.sublist(y, y + size)) row.sublist(x, x + size)];

int difference(Color a, Color b) {
  final dr = a[0] - b[0], dg = a[1] - b[1], db = a[2] - b[2];
  return dr * dr + dg * dg + db * db;
}

int overlapError(Picture out, int y, int x, Picture candidate, int overlap) {
  var total = 0;
  final size = candidate.length;
  for (var i = 0; i < size; i++) {
    for (var j = 0; j < size; j++) {
      if ((x > 0 && j < overlap) || (y > 0 && i < overlap)) {
        total += difference(candidate[i][j], out[y + i][x + j]);
      }
    }
  }
  return total;
}

List<int> choose(List<int> errors, double tolerance) {
  final best = errors.reduce(min);
  return [
    for (var i = 0; i < errors.length; i++)
      if (errors[i] <= best * (1 + tolerance)) i
  ];
}

List<List<int>> cumulative(List<List<int>> e) {
  final big = [List<int>.of(e[0])];
  for (var i = 1; i < e.length; i++) {
    final above = big[i - 1];
    big.add([
      for (var j = 0; j < e[i].length; j++)
        e[i][j] + above.sublist(max(0, j - 1), min(above.length, j + 2)).reduce(min)
    ]);
  }
  return big;
}

List<int> cut(List<List<int>> big) {
  final last = big.last;
  var j = last.indexOf(last.reduce(min));
  final path = [j];
  for (var i = big.length - 2; i >= 0; i--) {
    final lo = max(0, j - 1);
    final row = big[i].sublist(lo, min(big[i].length, j + 2));
    j = lo + row.indexOf(row.reduce(min));
    path.add(j);
  }
  return path.reversed.toList();
}

void pasteCut(Picture out, int y, int x, Picture candidate, int overlap) {
  final size = candidate.length;
  final keep = List.generate(size, (_) => List.filled(size, true));
  if (x > 0) {
    final e = [
      for (var i = 0; i < size; i++)
        [for (var j = 0; j < overlap; j++) difference(candidate[i][j], out[y + i][x + j])]
    ];
    final path = cut(cumulative(e));
    for (var i = 0; i < size; i++) {
      for (var j = 0; j < path[i]; j++) {
        keep[i][j] = false;
      }
    }
  }
  if (y > 0) {
    final e = [
      for (var j = 0; j < size; j++)
        [for (var i = 0; i < overlap; i++) difference(candidate[i][j], out[y + i][x + j])]
    ];
    final path = cut(cumulative(e));
    for (var j = 0; j < size; j++) {
      for (var i = 0; i < path[j]; i++) {
        keep[i][j] = false;
      }
    }
  }
  for (var i = 0; i < size; i++) {
    for (var j = 0; j < size; j++) {
      if (keep[i][j]) out[y + i][x + j] = candidate[i][j];
    }
  }
}

Picture quilt(Picture sample, int size, int overlap, int columns, int rows) {
  final step = size - overlap;
  final out = blank(rows * step + overlap, columns * step + overlap);
  final blocks = [for (final p in positions(sample, size, stride)) block(sample, p[0], p[1], size)];
  for (var r = 0; r < rows; r++) {
    for (var c = 0; c < columns; c++) {
      final y = r * step, x = c * step;
      final errors = [for (final b in blocks) overlapError(out, y, x, b, overlap)];
      pasteCut(out, y, x, blocks[pick(choose(errors, tolerance))], overlap);
    }
  }
  return out;
}

int wrappedError(Picture out, int y, int x, Picture candidate, int overlap) {
  final height = out.length, width = out[0].length;
  final size = candidate.length;
  final right = x + size > width, bottom = y + size > height;
  var total = 0;
  for (var i = 0; i < size; i++) {
    for (var j = 0; j < size; j++) {
      if ((x > 0 && j < overlap) ||
          (y > 0 && i < overlap) ||
          (right && j >= size - overlap) ||
          (bottom && i >= size - overlap)) {
        total += difference(candidate[i][j], out[(y + i) % height][(x + j) % width]);
      }
    }
  }
  return total;
}

void pasteSeamless(Picture out, int y, int x, Picture candidate, int overlap) {
  final height = out.length, width = out[0].length;
  final size = candidate.length;
  final keep = List.generate(size, (_) => List.filled(size, true));
  Color old(int i, int j) => out[(y + i) % height][(x + j) % width];
  final first = size - overlap;
  if (x > 0) {
    final path = cut(cumulative([
      for (var i = 0; i < size; i++) [for (var j = 0; j < overlap; j++) difference(candidate[i][j], old(i, j))]
    ]));
    for (var i = 0; i < size; i++) {
      for (var j = 0; j < path[i]; j++) {
        keep[i][j] = false;
      }
    }
  }
  if (x + size > width) {
    final path = cut(cumulative([
      for (var i = 0; i < size; i++) [for (var j = first; j < size; j++) difference(candidate[i][j], old(i, j))]
    ]));
    for (var i = 0; i < size; i++) {
      for (var j = first + path[i] + 1; j < size; j++) {
        keep[i][j] = false;
      }
    }
  }
  if (y > 0) {
    final path = cut(cumulative([
      for (var j = 0; j < size; j++) [for (var i = 0; i < overlap; i++) difference(candidate[i][j], old(i, j))]
    ]));
    for (var j = 0; j < size; j++) {
      for (var i = 0; i < path[j]; i++) {
        keep[i][j] = false;
      }
    }
  }
  if (y + size > height) {
    final path = cut(cumulative([
      for (var j = 0; j < size; j++) [for (var i = first; i < size; i++) difference(candidate[i][j], old(i, j))]
    ]));
    for (var j = 0; j < size; j++) {
      for (var i = first + path[j] + 1; i < size; i++) {
        keep[i][j] = false;
      }
    }
  }
  for (var i = 0; i < size; i++) {
    for (var j = 0; j < size; j++) {
      if (keep[i][j]) out[(y + i) % height][(x + j) % width] = candidate[i][j];
    }
  }
}

Picture quiltSeamless(Picture sample, int size, int overlap, int columns, int rows) {
  final step = size - overlap;
  final out = blank(rows * step, columns * step);
  final blocks = [for (final p in positions(sample, size, stride)) block(sample, p[0], p[1], size)];
  for (var r = 0; r < rows; r++) {
    for (var c = 0; c < columns; c++) {
      final y = r * step, x = c * step;
      final errors = [for (final b in blocks) wrappedError(out, y, x, b, overlap)];
      pasteSeamless(out, y, x, blocks[pick(choose(errors, tolerance))], overlap);
    }
  }
  return out;
}
