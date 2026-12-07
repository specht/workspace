// Zeigt, was deine Funktionen in tracing.dart zeichnen. Hier musst du nichts
// ändern. Aufruf, zum Beispiel:
//
//   dart run run.dart depth scene
//
// Erst, was gezeichnet wird: depth (je weiter weg, desto dunkler), normals (die
// Normale als Farbe), light (Licht und Schatten), steps (die Zahl der
// Schritte: blau wenige, grün mehr, rot sehr viele) oder soft (weiche
// Schatten, Üben und knobeln). Dann die Szene: scene, carved, blended oder
// lava. Das Bild steht danach in result.png, 320 × 240 Pixel.
import 'dart:io';
import 'dart:math';
import 'package:image/image.dart' as img;
import 'tracing.dart';

const w = 320, h = 240;
const eye = [0, 1.6, -4];
const modes = ['depth', 'normals', 'light', 'steps', 'soft'];
final scenes = <String, Distance>{'scene': scene, 'carved': carved, 'blended': blended, 'lava': lava};

List<double> ray(int i, int j) {
  final u = (2 * (i + 0.5) / w - 1) * w / h;
  final v = 1 - 2 * (j + 0.5) / h;
  return normalize([u, v - 0.25, 1.6]);
}

// wie Harts »work image«: blau bis 10 Schritte, grün um 50, rot ab 100
List<int> ramp(int n) {
  const stops = [
    [0, 30, 60, 200], [10, 40, 110, 230], [50, 40, 190, 80], [100, 230, 40, 30],
  ];
  for (var k = 1; k < stops.length; k++) {
    final a = stops[k - 1], b = stops[k];
    if (n <= b[0]) {
      final s = (n - a[0]) / (b[0] - a[0]);
      return [for (var c = 1; c < 4; c++) (a[c] + (b[c] - a[c]) * s).round()];
    }
  }
  return stops.last.sublist(1);
}

void main(List<String> args) {
  final mode = args.isNotEmpty ? args[0] : 'depth';
  final name = args.length > 1 ? args[1] : 'scene';
  if (!modes.contains(mode) || !scenes.containsKey(name)) {
    stderr.writeln('Aufruf: dart run run.dart depth scene (statt depth: ${modes.join(', ')}; statt scene: ${scenes.keys.join(', ')})');
    exit(1);
  }
  final distance = scenes[name]!;
  final watch = Stopwatch()..start();
  final out = img.Image(width: w, height: h);
  var hits = 0;
  for (var j = 0; j < h; j++) {
    for (var i = 0; i < w; i++) {
      final d = ray(i, j);
      List<int> c;
      if (mode == 'steps') {
        c = ramp(steps(eye, d, distance));
      } else {
        final t = trace(eye, d, distance);
        if (t == null) {
          c = mode == 'depth' || mode == 'normals' ? [24, 28, 40] : [172, 196, 222];
        } else {
          hits++;
          final p = add(eye, scale(d, t));
          if (mode == 'depth') {
            final g = (250 * max(0.08, 1 - t / 12)).round();
            c = [g, g, g];
          } else {
            final n = normal(p, distance);
            if (mode == 'normals') {
              c = [for (final x in n) (127.5 + 127.5 * x).round().clamp(0, 255)];
            } else {
              final b = mode == 'light'
                  ? light(p, n, distance)
                  : 0.2 + 0.8 * max(0.0, dot(n, lightDirection)) * softShadow(add(p, scale(n, 0.01)), 4, distance);
              c = [for (final f in [1, 0.96, 0.9]) (255 * b.clamp(0, 1) * f).round()];
            }
          }
        }
      }
      out.setPixelRgb(i, j, c[0], c[1], c[2]);
    }
  }
  File('result.png').writeAsBytesSync(img.encodePng(out));
  final note = hits > 0 || mode == 'steps' ? '' : ' Kein Strahl trifft etwas: Gibt trace schon ein t zurück?';
  print('$mode von $name in ${(watch.elapsedMilliseconds / 1000).toStringAsFixed(1)} s, gespeichert in result.png.$note');
}
