// Zeigt, was deine Funktionen in quilting.dart aus einem Beispiel machen.
// Hier musst du nichts ändern. Aufruf, zum Beispiel:
//
//   dart run run.dart bricks quilt
//
// Beispiel: bricks, pebbles, coffee oder eine eigene PNG-Datei; dann random
// (Blöcke ohne Wahl), quilt oder seamless; wenn du willst, die Blockgröße,
// die Zahl der Blöcke je Zeile und eine Zahl für den Zufall. Das Ergebnis
// steht danach in result.png; bei quilt und seamless liegt es in tiles.png
// noch einmal viermal nebeneinander, zwei mal zwei.
import 'dart:io';
import 'dart:math';
import 'package:image/image.dart' as img;
import 'quilting.dart';

const sizes = {'bricks': 24, 'pebbles': 20, 'coffee': 16};

img.Image picture(Picture rows, int copies) {
  final height = rows.length, width = rows[0].length;
  final out = img.Image(width: width * copies, height: height * copies);
  for (var y = 0; y < out.height; y++) {
    for (var x = 0; x < out.width; x++) {
      final c = rows[y % height][x % width];
      out.setPixelRgb(x, y, c[0], c[1], c[2]);
    }
  }
  return out;
}

void main(List<String> args) {
  if (args.length < 2) {
    stderr.writeln('Aufruf: dart run run.dart bricks quilt [Blockgröße] [Blöcke] [Zufall]');
    exit(1);
  }
  final name = args[0], mode = args[1];
  final file = name.endsWith('.png') ? name : '$name.png';
  final size = args.length > 2 ? int.parse(args[2]) : (sizes[name] ?? 20);
  final count = args.length > 3 ? int.parse(args[3]) : 8;
  seed(args.length > 4 ? int.parse(args[4]) : 1);

  final photo = img.decodePng(File(file).readAsBytesSync())!;
  final Picture sample = [
    for (var y = 0; y < photo.height; y++)
      [
        for (var x = 0; x < photo.width; x++)
          [photo.getPixel(x, y).r.toInt(), photo.getPixel(x, y).g.toInt(), photo.getPixel(x, y).b.toInt()]
      ]
  ];
  final overlap = max(2, size ~/ 6);

  final watch = Stopwatch()..start();
  final Picture result;
  switch (mode) {
    case 'random':
      result = blank(count * size, count * size);
      final corners = positions(sample, size, 1);
      for (var r = 0; r < count; r++) {
        for (var c = 0; c < count; c++) {
          final p = pick(corners);
          paste(result, r * size, c * size, block(sample, p[0], p[1], size));
        }
      }
    case 'quilt':
      result = quilt(sample, size, overlap, count, count);
    case 'seamless':
      result = quiltSeamless(sample, size, overlap, count, count);
    default:
      stderr.writeln('Unbekannt: $mode. Möglich sind random, quilt und seamless.');
      exit(1);
  }
  final seconds = watch.elapsedMilliseconds / 1000;

  File('result.png').writeAsBytesSync(img.encodePng(picture(result, 1)));
  if (mode != 'random') File('tiles.png').writeAsBytesSync(img.encodePng(picture(result, 2)));
  print('${result[0].length} × ${result.length} Pixel aus Blöcken mit $size Pixeln, '
      'Überlappung $overlap, in ${seconds.toStringAsFixed(1)} s');
  print('gespeichert in result.png${mode == 'random' ? '' : ' und tiles.png'}');
}
