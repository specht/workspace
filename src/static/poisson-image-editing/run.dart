// Zeigt, was deine Funktionen in poisson.dart aus einem Bild machen. Hier
// musst du nichts ändern. Aufruf, zum Beispiel:
//
//   dart run run.dart moon
//
// Möglich sind moon und floe (fill), water und balloon (clone), paste (der
// Ballon nur hineinkopiert), text (clone) und mixed (cloneMixed), decolor,
// repeat (die Kaffeebohnen nur zwei mal zwei nebeneinander) und tile (tileable).
// Das Ergebnis steht danach in result.png.
import 'dart:io';
import 'dart:math';
import 'package:image/image.dart' as img;
import 'poisson.dart';

const scenes = 'moon, floe, water, paste, balloon, text, mixed, decolor, repeat und tile';

Picture load(String name) {
  final photo = img.decodePng(File(name).readAsBytesSync())!;
  return [
    for (var y = 0; y < photo.height; y++)
      [
        for (var x = 0; x < photo.width; x++)
          [photo.getPixel(x, y).r.toInt(), photo.getPixel(x, y).g.toInt(), photo.getPixel(x, y).b.toInt()]
      ]
  ];
}

(Picture, Picture, Mask) balloonScene() {
  final lake = load('lake.png');
  final balloon = load('hot-air-balloon.png');
  final src = [for (final row in lake) List.of(row)];
  for (var i = 0; i < 60; i++) {
    for (var j = 0; j < 60; j++) {
      src[8 + i][230 + j] = balloon[i][j];
    }
  }
  return (lake, src, ellipse(320, 200, 260, 39, 24, 27));
}

Picture repeat(Picture rows) {
  final height = rows.length, width = rows[0].length;
  return [
    for (var y = 0; y < 2 * height; y++) [for (var x = 0; x < 2 * width; x++) rows[y % height][x % width]]
  ];
}

void main(List<String> args) {
  if (args.isEmpty) {
    stderr.writeln('Aufruf: dart run run.dart moon\nMöglich sind $scenes.');
    exit(1);
  }
  final scene = args[0];
  final watch = Stopwatch()..start();
  final Picture result;
  switch (scene) {
    case 'moon':
      result = fill(load('balloon.png'), ellipse(224, 175, 177, 45, 18, 18));
    case 'floe':
      result = fill(load('lake.png'), ellipse(320, 200, 175, 121, 30, 9));
    case 'water':
      final lake = load('lake.png');
      final beside = [
        for (final row in lake) [for (var x = 0; x < row.length; x++) row[max(0, x - 50)]]
      ];
      result = clone(lake, beside, ellipse(320, 200, 175, 121, 30, 9));
    case 'paste':
      final (lake, src, mask) = balloonScene();
      result = [
        for (var y = 0; y < 200; y++) [for (var x = 0; x < 320; x++) mask[y][x] ? src[y][x] : lake[y][x]]
      ];
    case 'balloon':
      final (lake, src, mask) = balloonScene();
      result = clone(lake, src, mask);
    case 'text':
      result = clone(load('bricks.png'), load('text.png'), box(240, 160, 24, 56, 215, 103));
    case 'mixed':
      result = cloneMixed(load('bricks.png'), load('text.png'), box(240, 160, 24, 56, 215, 103));
    case 'decolor':
      result = decolor(load('phone-box.png'), ellipse(224, 168, 112, 84, 34, 80));
    case 'repeat':
      result = repeat(load('coffee.png'));
    case 'tile':
      result = repeat(tileable(load('coffee.png')));
    default:
      stderr.writeln('Unbekannt: $scene. Möglich sind $scenes.');
      exit(1);
  }
  final seconds = watch.elapsedMilliseconds / 1000;

  final out = img.Image(width: result[0].length, height: result.length);
  for (var y = 0; y < out.height; y++) {
    for (var x = 0; x < out.width; x++) {
      final c = result[y][x];
      out.setPixelRgb(x, y, c[0], c[1], c[2]);
    }
  }
  File('result.png').writeAsBytesSync(img.encodePng(out));
  print('${out.width} × ${out.height} Pixel in ${seconds.toStringAsFixed(1)} s, gespeichert in result.png');
}
