// Zeigt, was deine Funktionen in seam.dart aus dem Leuchtturm machen. Hier
// musst du nichts ändern. Aufruf, zum Beispiel:
//
//   dart run run.dart energy
//
// Möglich sind energy, columns (removeColumns), pixels (removePixels), seam
// (die erste Naht in Rot), narrow (carve), lower (carveHeight), mast
// (removeObject), back (der Mast entfernt und das Bild wieder verbreitert),
// seams (die ersten 50 Nähte in Rot), widen, index (indexMap, für
// multisize.html) und forward (carveForward).
// Das Ergebnis steht danach in result.png.
import 'dart:convert';
import 'dart:io';
import 'dart:math';
import 'package:image/image.dart' as img;
import 'seam.dart';

const scenes = 'energy, columns, pixels, seam, narrow, lower, mast, back, seams, widen, index und forward';
const red = [225, 30, 30];
const mast = [11, 80, 18, 152]; // das Rechteck um den Mast: links, oben, rechts, unten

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

Picture paint(Picture picture, List<List<int>> paths) {
  final result = [for (final row in picture) [for (final c in row) List.of(c)]];
  for (final path in paths) {
    for (var y = 0; y < path.length; y++) {
      result[y][path[y]] = List.of(red);
    }
  }
  return result;
}

void main(List<String> args) {
  if (args.isEmpty) {
    stderr.writeln('Aufruf: dart run run.dart energy\nMöglich sind $scenes.');
    exit(1);
  }
  final scene = args[0];
  final picture = load('lighthouse.png');
  final width = picture[0].length, height = picture.length;
  final watch = Stopwatch()..start();
  final Picture result;
  switch (scene) {
    case 'energy':
      result = [for (final row in energy(picture)) [for (final v in row) List.filled(3, min(255, v))]];
    case 'columns':
      result = removeColumns(picture, 112);
    case 'pixels':
      result = removePixels(picture, 112);
    case 'seam':
      result = paint(picture, [seam(cumulative(energy(picture)))]);
    case 'narrow':
      result = carve(picture, 112);
    case 'lower':
      result = carveHeight(picture, 50);
    case 'mast':
      result = removeObject(picture, box(width, height, mast[0], mast[1], mast[2], mast[3]));
    case 'back':
      final small = removeObject(picture, box(width, height, mast[0], mast[1], mast[2], mast[3]));
      result = widen(small, width - small[0].length);
    case 'seams':
      result = paint(picture, firstSeams(picture, 50));
    case 'widen':
      result = widen(picture, 64);
    case 'index':
      final v = indexMap(picture, 128);
      File('index.json').writeAsStringSync(jsonEncode({'k': 128, 'index': v}));
      result = resize(picture, v, 160);
    case 'forward':
      result = carveForward(picture, 112);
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
  if (scene == 'index') print('Die Index-Karte steht in index.json. Öffne multisize.html mit »Go Live«.');
}
