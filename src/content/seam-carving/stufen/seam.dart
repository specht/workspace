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

// Ab hier schreibst du.

Grid energy(Picture picture) {
  final height = picture.length, width = picture[0].length;
  return List.generate(height, (y) => List.generate(width, (x) {
        final p = picture[y][x];
        var total = 0;
        if (width > 1) total += difference(p, x + 1 < width ? picture[y][x + 1] : picture[y][x - 1]);
        if (height > 1) total += difference(p, y + 1 < height ? picture[y + 1][x] : picture[y - 1][x]);
        return total;
      }));
}

Picture removeColumns(Picture picture, int k) {
  final e = energy(picture);
  final width = e[0].length;
  final sums = [for (var x = 0; x < width; x++) e.fold(0, (int s, row) => s + row[x])];
  final order = List.generate(width, (x) => x)
    ..sort((a, b) => sums[a] != sums[b] ? sums[a] - sums[b] : a - b);
  final gone = order.take(k).toSet();
  return [
    for (final row in picture) [for (var x = 0; x < width; x++) if (!gone.contains(x)) row[x]]
  ];
}

Picture removePixels(Picture picture, int k) {
  final e = energy(picture);
  return [
    for (var y = 0; y < picture.length; y++)
      () {
        final row = picture[y];
        final order = List.generate(row.length, (x) => x)
          ..sort((a, b) => e[y][a] != e[y][b] ? e[y][a] - e[y][b] : a - b);
        final gone = order.take(k).toSet();
        return [for (var x = 0; x < row.length; x++) if (!gone.contains(x)) row[x]];
      }()
  ];
}

Grid cumulative(Grid e) {
  final m = [List.of(e[0])];
  for (var y = 1; y < e.length; y++) {
    final above = m[y - 1];
    m.add([
      for (var x = 0; x < e[y].length; x++)
        e[y][x] + above.sublist(max(0, x - 1), min(above.length, x + 2)).reduce(min)
    ]);
  }
  return m;
}

List<int> seam(Grid m) {
  final last = m.last;
  var x = last.indexOf(last.reduce(min));
  final path = [x];
  for (var y = m.length - 2; y >= 0; y--) {
    final lo = max(0, x - 1);
    final row = m[y].sublist(lo, min(m[y].length, x + 2));
    x = lo + row.indexOf(row.reduce(min));
    path.add(x);
  }
  return path.reversed.toList();
}

List<List<T>> removeSeam<T>(List<List<T>> grid, List<int> path) => [
      for (var y = 0; y < grid.length; y++) [...grid[y].sublist(0, path[y]), ...grid[y].sublist(path[y] + 1)]
    ];

Picture carve(Picture picture, int k) {
  for (var i = 0; i < k; i++) {
    picture = removeSeam(picture, seam(cumulative(energy(picture))));
  }
  return picture;
}

List<List<T>> transpose<T>(List<List<T>> grid) => [
      for (var x = 0; x < grid[0].length; x++) [for (var y = 0; y < grid.length; y++) grid[y][x]]
    ];

Picture carveHeight(Picture picture, int k) => transpose(carve(transpose(picture), k));

Picture removeObject(Picture picture, Mask mask) {
  while (mask.any((row) => row.any((v) => v))) {
    final e = energy(picture);
    for (var y = 0; y < e.length; y++) {
      for (var x = 0; x < e[0].length; x++) {
        if (mask[y][x]) e[y][x] = remove;
      }
    }
    final path = seam(cumulative(e));
    picture = removeSeam(picture, path);
    mask = removeSeam(mask, path);
  }
  return picture;
}

List<List<int>> firstSeams(Picture picture, int k) {
  var places = [for (final row in picture) List.generate(row.length, (x) => x)];
  final seams = <List<int>>[];
  for (var i = 0; i < k; i++) {
    final path = seam(cumulative(energy(picture)));
    seams.add([for (var y = 0; y < path.length; y++) places[y][path[y]]]);
    picture = removeSeam(picture, path);
    places = removeSeam(places, path);
  }
  return seams;
}

Picture widen(Picture picture, int k) {
  final width = picture[0].length;
  final doubled = [for (final _ in picture) <int>{}];
  for (final path in firstSeams(picture, k)) {
    for (var y = 0; y < path.length; y++) {
      doubled[y].add(path[y]);
    }
  }
  return [
    for (var y = 0; y < picture.length; y++)
      [
        for (var x = 0; x < width; x++) ...[
          picture[y][x],
          if (doubled[y].contains(x))
            [
              for (var c = 0; c < 3; c++)
                (picture[y][x][c] + (x + 1 < width ? picture[y][x + 1] : picture[y][x])[c]) ~/ 2
            ]
        ]
      ]
  ];
}

Grid indexMap(Picture picture, int k) {
  final v = [for (final row in picture) List.filled(row.length, k)];
  final seams = firstSeams(picture, k);
  for (var t = 0; t < seams.length; t++) {
    for (var y = 0; y < seams[t].length; y++) {
      v[y][seams[t][y]] = t;
    }
  }
  return v;
}

Picture resize(Picture picture, Grid v, int width) {
  final limit = picture[0].length - width;
  return [
    for (var y = 0; y < picture.length; y++)
      [for (var x = 0; x < picture[y].length; x++) if (v[y][x] >= limit) picture[y][x]]
  ];
}

List<int> costs(Picture picture, int y, int x) {
  final height = picture.length, width = picture[0].length;
  Color at(int qy, int qx) =>
      qy >= 0 && qy < height && qx >= 0 && qx < width ? picture[qy][qx] : picture[y][x];
  final left = at(y, x - 1), right = at(y, x + 1), above = at(y - 1, x);
  final up = difference(right, left);
  return [up + difference(above, left), up, up + difference(above, right)];
}

Grid cumulativeForward(Picture picture) {
  final height = picture.length, width = picture[0].length;
  final m = [List.generate(width, (x) => costs(picture, 0, x)[1])];
  for (var y = 1; y < height; y++) {
    final row = <int>[];
    for (var x = 0; x < width; x++) {
      final c = costs(picture, y, x);
      var best = m[y - 1][x] + c[1];
      if (x > 0) best = min(best, m[y - 1][x - 1] + c[0]);
      if (x + 1 < width) best = min(best, m[y - 1][x + 1] + c[2]);
      row.add(best);
    }
    m.add(row);
  }
  return m;
}

List<int> seamForward(Picture picture, Grid m) {
  final width = m[0].length;
  final last = m.last;
  var x = last.indexOf(last.reduce(min));
  final path = [x];
  for (var y = m.length - 1; y > 0; y--) {
    final c = costs(picture, y, x);
    int? best;
    var step = 0;
    for (final dx in [-1, 0, 1]) {
      if (x + dx < 0 || x + dx >= width) continue;
      final v = m[y - 1][x + dx] + c[dx + 1];
      if (best == null || v < best) {
        best = v;
        step = dx;
      }
    }
    x += step;
    path.add(x);
  }
  return path.reversed.toList();
}

Picture carveForward(Picture picture, int k) {
  for (var i = 0; i < k; i++) {
    picture = removeSeam(picture, seamForward(picture, cumulativeForward(picture)));
  }
  return picture;
}
