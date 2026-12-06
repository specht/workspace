// Zeigt, was deine Funktionen in textures.dart zeichnen. Hier musst du
// nichts ändern. Aufruf, zum Beispiel:
//
//   dart run run.dart marble
//
// noise, fractal, turbulence, boringMarble, marble, clouds oder corona.
// Das Bild zeigt x und y von 0 bis 6, 400 × 400 Pixel, und steht danach in
// result.png.
import 'dart:io';
import 'package:image/image.dart' as img;
import 'textures.dart';

const size = 400;

void main(List<String> args) {
  if (args.isEmpty) {
    stderr.writeln('Aufruf: dart run run.dart marble (oder noise, fractal, turbulence, boringMarble, clouds, corona)');
    exit(1);
  }
  final texture = args[0];
  const pixel = 6 / size;
  List<double> gray(double v) => [v * 255, v * 255, v * 255];
  final Map<String, List<double> Function(double, double)> colors = {
    'noise': (x, y) => gray(0.5 + 0.5 * noise(x, y)),
    'fractal': (x, y) => gray(0.5 + 0.5 * fractal(x, y, 6)),
    'turbulence': (x, y) => gray(turbulence(x, y, pixel)),
    'boringMarble': (x, y) => boringMarble(x, y),
    'marble': (x, y) => marble(x, y, pixel),
    'clouds': (x, y) => clouds(x, y, pixel),
    'corona': (x, y) => corona(x, y, pixel),
  };
  final color = colors[texture];
  if (color == null) {
    stderr.writeln('Unbekannte Textur: $texture');
    exit(1);
  }
  final watch = Stopwatch()..start();
  final image = img.Image(width: size, height: size);
  for (var py = 0; py < size; py++) {
    for (var px = 0; px < size; px++) {
      final c = color(px * pixel, py * pixel);
      int v(int i) => c[i].round().clamp(0, 255);
      image.setPixelRgb(px, py, v(0), v(1), v(2));
    }
  }
  File('result.png').writeAsBytesSync(img.encodePng(image));
  print('$texture in ${(watch.elapsedMilliseconds / 1000).toStringAsFixed(1)} s, gespeichert in result.png');
}
