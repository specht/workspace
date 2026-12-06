// Zeigt, was deine Funktionen in quantize.dart aus einem Foto machen. Hier
// musst du nichts ändern. Aufruf, zum Beispiel:
//
//   dart run run.dart street.png medianCut 16 dither
//
// Foto: street.png oder aurora.png; Palette: fixed, popularity oder
// medianCut; dann die Zahl der Farben und, wenn du willst, dither.
// Das Ergebnis steht danach in result.png.
import 'dart:io';
import 'package:image/image.dart' as img;
import 'quantize.dart';

const fixed = [[0, 0, 0], [255, 0, 0], [0, 255, 0], [0, 0, 255],
               [255, 255, 0], [255, 0, 255], [0, 255, 255], [255, 255, 255]];

void main(List<String> args) {
  if (args.length < 2) {
    stderr.writeln('Aufruf: dart run run.dart street.png medianCut 16 [dither]');
    exit(1);
  }
  final file = args[0], method = args[1];
  final k = args.length > 2 ? int.parse(args[2]) : 16;
  final withDither = args.length > 3 && args[3] == 'dither';
  final image = img.decodePng(File(file).readAsBytesSync())!;
  final pixels = <List<int>>[];
  for (var y = 0; y < image.height; y++) {
    for (var x = 0; x < image.width; x++) {
      final p = image.getPixel(x, y);
      pixels.add([p.r.toInt(), p.g.toInt(), p.b.toInt()]);
    }
  }

  final watch = Stopwatch()..start();
  final List<List<int>> palette;
  switch (method) {
    case 'fixed':
      palette = fixed;
    case 'popularity':
      palette = popularity(pixels, k);
    case 'medianCut':
      palette = medianCut(pixels, k);
    default:
      stderr.writeln('Unbekannte Palette: $method');
      exit(1);
  }
  final result = withDither ? dither(pixels, image.width, palette) : redraw(pixels, palette);
  if (result.length != pixels.length) {
    stderr.writeln('Es kommt noch nicht für jedes Pixel eine Farbe heraus.');
    exit(1);
  }
  final seconds = watch.elapsedMilliseconds / 1000;

  final out = img.Image(width: image.width, height: image.height);
  for (var i = 0; i < result.length; i++) {
    final c = result[i];
    out.setPixelRgb(i % image.width, i ~/ image.width, c[0], c[1], c[2]);
  }
  File('result.png').writeAsBytesSync(img.encodePng(out));
  print('${palette.length} Farben: ${palette.join(' ')}');
  print('${pixels.length} Pixel in ${seconds.toStringAsFixed(1)} s, gespeichert in result.png');
}
