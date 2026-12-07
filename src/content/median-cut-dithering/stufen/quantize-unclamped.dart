// Median Cut und Dithering: dither genau wie im Paper, ohne Grenze für die Werte (der Stand vor »Die Schlieren«), nach Heckbert,
// »Color Image Quantization for Frame Buffer Display« (SIGGRAPH 1982).
// Eine Farbe ist eine Liste [r, g, b] mit Werten von 0 bis 255, ein Bild
// eine Liste von Farben, Zeile für Zeile.

// Measuring Quantization Error: der Abstand zweier Farben, im Quadrat
num distance(List<num> a, List<num> b) {
  final dr = a[0] - b[0], dg = a[1] - b[1], db = a[2] - b[2];
  return dr * dr + dg * dg + db * db;
}

// Phase 3: die Farbe der Palette, die einer Farbe am nächsten liegt
List<int> nearest(List<num> color, List<List<int>> palette) {
  var best = palette[0];
  for (final p in palette) {
    if (distance(color, p) < distance(color, best)) best = p;
  }
  return best;
}

// Phase 4: das Bild neu zeichnen, jedes Pixel in der nächsten Farbe
List<List<int>> redraw(List<List<int>> pixels, List<List<int>> palette) {
  return [for (final color in pixels) nearest(color, palette)];
}

// Phase 1: 5 statt 8 Bit je Farbe, auf ein Vielfaches von 8 abgerundet
List<int> coarse(List<int> color) {
  return [for (final v in color) v - v % 8];
}

// Phase 2, der Popularity Algorithm: die k häufigsten groben Farben
List<List<int>> popularity(List<List<int>> pixels, int k) {
  final counts = <String, int>{};
  for (final color in pixels) {
    final key = coarse(color).join(',');
    counts[key] = (counts[key] ?? 0) + 1;
  }
  final keys = counts.keys.toList()..sort((a, b) => counts[b]! - counts[a]!);
  return [for (final key in keys.take(k)) key.split(',').map(int.parse).toList()];
}

// Median Cut: die Richtung, in der die Farben am weitesten auseinanderliegen
int longestSide(List<List<int>> colors) {
  var best = 0, bestRange = -1;
  for (var c = 0; c < 3; c++) {
    var low = 255, high = 0;
    for (final color in colors) {
      if (color[c] < low) low = color[c];
      if (color[c] > high) high = color[c];
    }
    if (high - low > bestRange) {
      best = c;
      bestRange = high - low;
    }
  }
  return best;
}

// eine Box am Median teilen: nach der längsten Seite sortieren, halbieren
List<List<List<int>>> split(List<List<int>> colors) {
  final c = longestSide(colors);
  final sorted = [...colors]..sort((a, b) => a[c] - b[c]);
  final half = sorted.length ~/ 2;
  return [sorted.sublist(0, half), sorted.sublist(half)];
}

// die Farbe, die eine Box vertritt: der Mittelwert, gerundet
List<int> average(List<List<int>> colors) {
  final sum = [0, 0, 0];
  for (final color in colors) {
    for (var c = 0; c < 3; c++) {
      sum[c] += color[c];
    }
  }
  return [for (final s in sum) (s / colors.length).round()];
}

// Phase 2, Median Cut: so lange die Box mit den meisten Farben teilen,
// bis es k Boxen sind; jede gibt ihren Mittelwert
List<List<int>> medianCut(List<List<int>> pixels, int k) {
  final boxes = [pixels];
  while (boxes.length < k) {
    var i = 0;
    for (var j = 1; j < boxes.length; j++) {
      if (boxes[j].length > boxes[i].length) i = j;
    }
    if (boxes[i].length < 2) break;
    final halves = split(boxes[i]);
    boxes.replaceRange(i, i + 1, halves);
  }
  return [for (final box in boxes) average(box)];
}

// Phase 4 mit Dithering: der Fehler jedes Pixels geht zu 3/8 nach rechts,
// zu 3/8 nach unten und zu 1/4 schräg nach rechts unten; was über den Rand
// fällt, verfällt. Dazu, was das Paper nicht sagt: jeder Wert bleibt
// zwischen 0 und 255, sonst wächst der Fehler, wo die Palette eine Farbe
// nicht mischen kann, und läuft als Schliere durchs Bild.
List<List<int>> dither(List<List<int>> pixels, int width, List<List<int>> palette) {
  final work = [for (final color in pixels) <double>[for (final v in color) v.toDouble()]];
  final height = pixels.length ~/ width;
  final out = <List<int>>[];
  const spread = [[1, 0, 3 / 8], [0, 1, 3 / 8], [1, 1, 1 / 4]];
  for (var y = 0; y < height; y++) {
    for (var x = 0; x < width; x++) {
      final i = y * width + x;
      final chosen = nearest(work[i], palette);
      out.add(chosen);
      final error = [for (var c = 0; c < 3; c++) work[i][c] - chosen[c]];
      for (final s in spread) {
        final dx = s[0] as int, dy = s[1] as int, share = s[2] as double;
        if (x + dx < width && y + dy < height) {
          final n = work[(y + dy) * width + x + dx];
          for (var c = 0; c < 3; c++) {
            n[c] += error[c] * share;
          }
        }
      }
    }
  }
  return out;
}

// Üben und knobeln: die vier Gewichte, wie Floyd und Steinberg sie 1975
// angaben und wie sie heute in den Lehrbüchern stehen
List<List<int>> ditherClassic(List<List<int>> pixels, int width, List<List<int>> palette) {
  final work = [for (final color in pixels) <double>[for (final v in color) v.toDouble()]];
  final height = pixels.length ~/ width;
  final out = <List<int>>[];
  const spread = [[1, 0, 7 / 16], [-1, 1, 3 / 16], [0, 1, 5 / 16], [1, 1, 1 / 16]];
  for (var y = 0; y < height; y++) {
    for (var x = 0; x < width; x++) {
      final i = y * width + x;
      final chosen = nearest(work[i], palette);
      out.add(chosen);
      final error = [for (var c = 0; c < 3; c++) work[i][c] - chosen[c]];
      for (final s in spread) {
        final dx = s[0] as int, dy = s[1] as int, share = s[2] as double;
        if (x + dx >= 0 && x + dx < width && y + dy < height) {
          final n = work[(y + dy) * width + x + dx];
          for (var c = 0; c < 3; c++) {
            n[c] = (n[c] + error[c] * share).clamp(0, 255).toDouble();
          }
        }
      }
    }
  }
  return out;
}

// Üben und knobeln: ein Schritt von Lloyds Verfahren: jede Farbe der Palette
// wird der Mittelwert der Pixel, die ihr am nächsten liegen; eine Farbe, der
// kein Pixel am nächsten liegt, bleibt
List<List<int>> improve(List<List<int>> pixels, List<List<int>> palette) {
  final groups = [for (final _ in palette) <List<int>>[]];
  for (final color in pixels) {
    var best = 0;
    for (var j = 0; j < palette.length; j++) {
      if (distance(color, palette[j]) < distance(color, palette[best])) best = j;
    }
    groups[best].add(color);
  }
  return [for (var j = 0; j < palette.length; j++) groups[j].isEmpty ? palette[j] : average(groups[j])];
}
