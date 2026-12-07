// Poisson Image Editing: alle Funktionen fertig, nach Patrick Pérez, Michel
// Gangnet und Andrew Blake, »Poisson Image Editing« (SIGGRAPH 2003).
// Eine Farbe ist eine Liste [r, g, b] mit Werten von 0 bis 255, ein Bild eine
// Liste von Zeilen, jede Zeile eine Liste von Farben: bild[y][x] ist das Pixel
// in Zeile y und Spalte x. Gerechnet wird mit einem Kanal nach dem anderen:
// ein Kanal ist eine Liste von Zeilen mit Kommazahlen, eine Maske (Omega im
// Paper) eine Liste von Zeilen mit true und false.
import 'dart:math';

typedef Color = List<int>;
typedef Picture = List<List<Color>>;
typedef Channel = List<List<double>>;
typedef Mask = List<List<bool>>;

// Gegeben: ein Kanal aus einem Bild, drei Kanäle zurück zu einem Bild
// (gerundet, auf 0 bis 255 begrenzt), ein Kanal voller gleicher Zahlen.
Channel channel(Picture picture, int c) =>
    [for (final row in picture) [for (final color in row) color[c].toDouble()]];

Picture combine(Channel red, Channel green, Channel blue) {
  int byte(double v) => (v + 0.5).floor().clamp(0, 255);
  return [
    for (var y = 0; y < red.length; y++)
      [for (var x = 0; x < red[0].length; x++) [byte(red[y][x]), byte(green[y][x]), byte(blue[y][x])]]
  ];
}

Channel grid(int width, int height, double value) =>
    List.generate(height, (_) => List.filled(width, value));

// Gegeben: Masken, ein Rechteck von left bis right und von top bis bottom
// (jeweils mit dem Rand) und eine Ellipse um (cx, cy) mit den Radien rx und ry.
Mask box(int width, int height, int left, int top, int right, int bottom) => List.generate(
    height, (y) => List.generate(width, (x) => left <= x && x <= right && top <= y && y <= bottom));

Mask ellipse(int width, int height, num cx, num cy, num rx, num ry) => List.generate(height,
    (y) => List.generate(width, (x) => pow((x - cx) / rx, 2) + pow((y - cy) / ry, 2) <= 1));

// Gegeben: ein Bild in Graustufen, mit der Helligkeit jeder Farbe.
Picture grey(Picture picture) => [
      for (final row in picture)
        [
          for (final c in row)
            List.filled(3, (0.299 * c[0] + 0.587 * c[1] + 0.114 * c[2] + 0.5).floor())
        ]
    ];

const limit = 0.01;       // aufhören, wenn sich kein Pixel mehr um so viel ändert
const maxSweeps = 5000;   // aber spätestens nach so vielen Durchgängen
const sorOmega = 1.9;    // für die Überrelaxation

// Ab hier schreibst du.

List<List<int>> neighbors(int x, int y, int width, int height) => [
      for (final q in [[x - 1, y], [x + 1, y], [x, y - 1], [x, y + 1]])
        if (q[0] >= 0 && q[0] < width && q[1] >= 0 && q[1] < height) q
    ];

double sweep(Channel f, Mask mask, Channel b, [double omega = 1]) {
  final height = f.length, width = f[0].length;
  var largest = 0.0;
  for (var y = 0; y < height; y++) {
    for (var x = 0; x < width; x++) {
      if (!mask[y][x]) continue;
      final n = neighbors(x, y, width, height);
      var total = b[y][x];
      for (final q in n) {
        total += f[q[1]][q[0]];
      }
      final value = f[y][x] + omega * (total / n.length - f[y][x]);
      largest = max(largest, (value - f[y][x]).abs());
      f[y][x] = value;
    }
  }
  return largest;
}

int solve(Channel f, Mask mask, Channel b, [double omega = 1]) {
  var count = 0;
  while (count < maxSweeps) {
    count++;
    if (sweep(f, mask, b, omega) < limit) break;
  }
  return count;
}

Picture fill(Picture picture, Mask mask) {
  final zero = grid(picture[0].length, picture.length, 0);
  final channels = [
    for (var c = 0; c < 3; c++) channel(picture, c)
  ];
  for (final f in channels) {
    solve(f, mask, zero, sorOmega);
  }
  return combine(channels[0], channels[1], channels[2]);
}

double laplacian(Channel g, int x, int y) {
  final n = neighbors(x, y, g[0].length, g.length);
  var total = n.length * g[y][x];
  for (final q in n) {
    total -= g[q[1]][q[0]];
  }
  return total;
}

Picture clone(Picture dest, Picture src, Mask mask) {
  final channels = <Channel>[];
  for (var c = 0; c < 3; c++) {
    final f = channel(dest, c), g = channel(src, c);
    final b = [
      for (var y = 0; y < g.length; y++)
        [for (var x = 0; x < g[0].length; x++) mask[y][x] ? laplacian(g, x, y) : 0.0]
    ];
    solve(f, mask, b, sorOmega);
    channels.add(f);
  }
  return combine(channels[0], channels[1], channels[2]);
}

double mixedGuidance(Channel fs, Channel g, int x, int y) {
  var total = 0.0;
  for (final q in neighbors(x, y, g[0].length, g.length)) {
    final d = fs[y][x] - fs[q[1]][q[0]];
    final s = g[y][x] - g[q[1]][q[0]];
    total += d.abs() > s.abs() ? d : s;
  }
  return total;
}

Picture cloneMixed(Picture dest, Picture src, Mask mask) {
  final channels = <Channel>[];
  for (var c = 0; c < 3; c++) {
    final f = channel(dest, c), g = channel(src, c);
    final b = [
      for (var y = 0; y < g.length; y++)
        [for (var x = 0; x < g[0].length; x++) mask[y][x] ? mixedGuidance(f, g, x, y) : 0.0]
    ];
    solve(f, mask, b, sorOmega);
    channels.add(f);
  }
  return combine(channels[0], channels[1], channels[2]);
}

Picture decolor(Picture picture, Mask mask) => clone(grey(picture), picture, mask);

Picture tileable(Picture picture) {
  final height = picture.length, width = picture[0].length;
  final mask = box(width, height, 1, 1, width - 2, height - 2);
  final channels = <Channel>[];
  for (var c = 0; c < 3; c++) {
    final g = channel(picture, c), f = channel(picture, c);
    for (var x = 0; x < width; x++) {
      f[0][x] = f[height - 1][x] = (g[0][x] + g[height - 1][x]) / 2;
    }
    for (var y = 0; y < height; y++) {
      f[y][0] = f[y][width - 1] = (g[y][0] + g[y][width - 1]) / 2;
    }
    final corner = (g[0][0] + g[0][width - 1] + g[height - 1][0] + g[height - 1][width - 1]) / 4;
    f[0][0] = f[0][width - 1] = f[height - 1][0] = f[height - 1][width - 1] = corner;
    final b = [
      for (var y = 0; y < height; y++)
        [for (var x = 0; x < width; x++) mask[y][x] ? laplacian(g, x, y) : 0.0]
    ];
    solve(f, mask, b, sorOmega);
    channels.add([for (final row in f.sublist(0, height - 1)) row.sublist(0, width - 1)]);
  }
  return combine(channels[0], channels[1], channels[2]);
}
