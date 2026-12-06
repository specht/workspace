// Zeigt, was deine Funktionen in morph.dart aus den beiden Gesichtern machen.
// Hier musst du nichts ändern. Aufruf, zum Beispiel:
//
//   dart run run.dart morph 0.5
//
// fade (nur überblenden), warp (nur das erste Gesicht verbiegen) oder morph,
// dann t von 0 bis 1. Das Bild steht danach in result.png, 256 × 256 Pixel.
import 'dart:convert';
import 'dart:io';
import 'package:image/image.dart' as img;
import 'morph.dart';

const a = 1.0, b = 2.0, p = 0.5;
const size = 256;

List<List<int>> loadFace(String file) {
  final image = img.decodePng(File(file).readAsBytesSync())!;
  return [
    for (var y = 0; y < size; y++)
      for (var x = 0; x < size; x++) [image.getPixel(x, y).r.toInt(), image.getPixel(x, y).g.toInt(), image.getPixel(x, y).b.toInt()]
  ];
}

List<List<List<num>>> readLines(dynamic json) => [
      for (final l in json) [for (final pt in l) [for (final v in pt) (v as num).toDouble()]]
    ];

void main(List<String> args) {
  if (args.length < 2 || !['fade', 'warp', 'morph'].contains(args[0])) {
    stderr.writeln('Aufruf: dart run run.dart morph 0.5 (oder fade, warp)');
    exit(1);
  }
  final mode = args[0], t = double.parse(args[1]);
  final faceA = loadFace('face-a.png'), faceB = loadFace('face-b.png');
  final lines = jsonDecode(File('lines.json').readAsStringSync());
  final linesA = readLines(lines['a']), linesB = readLines(lines['b']);
  final linesT = interpolateLines(linesA, linesB, t);
  List<int> sample(List<List<int>> face, List<double> pt) =>
      face[pt[1].round().clamp(0, size - 1) * size + pt[0].round().clamp(0, size - 1)];
  final watch = Stopwatch()..start();
  final out = img.Image(width: size, height: size);
  for (var y = 0; y < size; y++) {
    for (var x = 0; x < size; x++) {
      final List<num> c;
      final pt = [x, y];
      if (mode == 'fade') {
        c = blend(faceA[y * size + x], faceB[y * size + x], t);
      } else if (mode == 'warp') {
        c = sample(faceA, warpPoint(pt, linesT, linesA, a, b, p));
      } else {
        c = blend(sample(faceA, warpPoint(pt, linesT, linesA, a, b, p)), sample(faceB, warpPoint(pt, linesT, linesB, a, b, p)), t);
      }
      int v(int i) => c[i].round().clamp(0, 255);
      out.setPixelRgb(x, y, v(0), v(1), v(2));
    }
  }
  File('result.png').writeAsBytesSync(img.encodePng(out));
  print('$mode bei t = $t in ${(watch.elapsedMilliseconds / 1000).toStringAsFixed(1)} s, gespeichert in result.png');
}
