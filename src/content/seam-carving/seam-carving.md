<div class='meta'>
image: teaser.webp
image_alt: "Links ein Foto: ein roter Leuchtturm mit weißer Spitze in den Dünen, blauer Himmel, eine Wolkenbank, rechts ein Haus mit rotem Dach. Durch Himmel, Wolken und Gras laufen viele dünne rote Linien von oben nach unten, die um den Turm und das Haus herumführen. Rechts dasselbe Foto ein Drittel schmaler: Leuchtturm und Haus sind so breit wie vorher, Himmel und Gras sind schmaler geworden."
kind: projekt
languages: [ruby, python, dart, javascript]
language: Ruby / Python / Dart / JS
duration: 3 Doppelstunden
curriculum: "Oberstufe: Vertiefung Computergrafik (Bildbearbeitung, inhaltsabhängiges Skalieren), Algorithmen und Datenstrukturen (dynamische Programmierung)"
topics: [computergrafik, bildalgorithmen]
requires: [image-quilting]
reference: [papers, workspace]
</div>

<div
    class="autotoc-secondary-trigger"
    data-title="Auf dieser Seite"
    data-levels="h2,h3">
</div>

# Seam Carving

<p class='abstract'>
Ein Foto soll schmaler werden, aber der Leuchtturm darauf nicht. Skalieren macht ihn dünner, Abschneiden nimmt den Rand weg. 2007 zeigten Shai Avidan und Ariel Shamir einen dritten Weg: Man entfernt immer wieder eine Naht aus Pixeln, die niemand vermisst, von oben nach unten quer durch das Bild. Du liest ihr Paper, findest die billigste Naht mit dynamischer Programmierung, machst den Leuchtturm schmaler und breiter, lässt einen Mast verschwinden und baust ein Bild, das sich jeder Breite anpasst.
</p>

<img class='full fit-width' src='teaser.webp' alt='Links ein Foto: ein roter Leuchtturm mit weißer Spitze in den Dünen, blauer Himmel, eine Wolkenbank, rechts ein Haus mit rotem Dach. Durch Himmel, Wolken und Gras laufen viele dünne rote Linien von oben nach unten, die um den Turm und das Haus herumführen. Rechts dasselbe Foto ein Drittel schmaler: Leuchtturm und Haus sind so breit wie vorher, Himmel und Gras sind schmaler geworden.'>

<p class='small text-body-secondary'>Links die ersten 80 von 330 Nähten, rechts das Foto ohne alle 330. Foto: Dietmar Rabich, 2026, CC BY-SA 4.0 (<a href='https://commons.wikimedia.org/wiki/File:De_Cocksdorp_(NL),_Leuchtturm_--_2026_--_0325.jpg'>Leuchtturm von De Cocksdorp auf Texel</a>), zugeschnitten.</p>

## Der Fund

Das Foto rechts ist ein Drittel schmaler als das links. Der Leuchtturm und
das Haus sind genauso breit wie vorher, und trotzdem ist nichts abgeschnitten:
Die Wolkenbank reicht noch von Rand zu Rand, das Gras auch. Weggefallen sind
Pixel aus dem Himmel, den Wolken und dem Gras, auf den roten Linien links.

_task(vorhersage)

<!-- after: vorhersage -->
Die erste Antwort ist die Idee des Papers. Eine solche Linie heißt **Naht**,
im Englischen **seam**: ein Weg von oben nach unten mit genau einem Pixel in
jeder Zeile, von Zeile zu Zeile höchstens eine Spalte nach links oder rechts.
Nimmt man ihre Pixel heraus, rückt der Rest jeder Zeile zusammen, und das
Bild ist eine Spalte schmaler. Läuft die Naht durch Himmel, merkt man davon
nichts.
<!-- /after -->

## Das Paper

<div class='book'>
<i class='bi bi-file-earmark-text'></i>
<p><strong>Seam Carving for Content-Aware Image Resizing</strong>, Shai Avidan und Ariel Shamir, ACM Transactions on Graphics 26(3), SIGGRAPH 2007. Bilder schmaler und breiter machen, indem man Nähte aus Pixeln entfernt oder verdoppelt: <a href='https://doi.org/10.1145/1276377.1276390'>bei der ACM</a>, frei zu lesen.</p>
</div>

Shai Avidan forschte damals bei den Mitsubishi Electric Research Labs (MERL)
in Cambridge, USA, Ariel Shamir am Interdisciplinary Center in Herzliya,
Israel, und ebenfalls bei MERL. Ihr Paper wurde auf der SIGGRAPH 2007
vorgetragen. Es ist das letzte der Reihe und das, bei dem du am meisten
selbst liest: Die Seite erklärt weniger und schickt dich öfter ins Paper.
Zitiert werden darin zwei Paper, die du kennst: [Image
Quilting](/image-quilting) und [Poisson Image Editing](/poisson-image-editing).

Lies das Paper im ersten Durchgang, wie auf der Seite
[Ein Paper lesen](/reference/papers#der-erste-durchgang-ueberfliegen): Abstract,
Introduction, die Bilder und den Schluss. Ein Wort kommt ständig vor: Die
**Energie** eines Pixels sagt, wie wichtig es ist. Wo sich die Farbe von
Pixel zu Pixel kaum ändert, wie im Himmel, ist sie klein, an Kanten groß.

_task(figure-3)

<!-- after: figure-3 -->
Figure 2 zeigt fünf Arten, ein Bild schmaler zu machen, Figure 3, wie viel
Energie jede dabei übrig lässt. Wer einfach die unwichtigsten Pixel weglässt,
wo immer sie liegen, behält am meisten, aber jede Zeile verliert
verschieden viele Pixel, und das Bild franst aus. Nähte nehmen aus jeder
Zeile genau ein Pixel, und das Bild bleibt ein Rechteck ohne Zickzack. Für
Avidan und Shamir ist das der beste Ausgleich zwischen beidem.
<!-- /after -->

## Einrichten

Leg im Terminal einen Ordner an und hol die Dateien, mit denen du arbeitest:

<!-- language: ruby -->
```bash_copy
mkdir -p ~/seam
cd ~/seam
wget ${web_root}/seam-carving/seam.rb \
     ${web_root}/seam-carving/run.rb \
     ${web_root}/seam-carving/lighthouse.png \
     ${web_root}/seam-carving/multisize.html
gem install chunky_png
```

`seam.rb` beginnt mit dem, was gegeben ist, darunter stehen die Funktionen,
die du schreibst. Ein Bild ist wie bei Image Quilting ein Array von Zeilen,
jede Zeile ein Array von Farben `[r, g, b]`. Gegeben sind `difference`, das
sagt, wie verschieden zwei Farben sind, und `box` für eine Maske:

<!-- page-code: own -->
```ruby
difference([200, 30, 30], [60, 120, 210])   # 140 + 90 + 180 = 410
maske = box(256, 200, 11, 80, 18, 152)      # Breite, Höhe, links, oben, rechts, unten
maske[100][14]                              # true
```

`run.rb` ruft deine Funktionen mit dem Foto des Leuchtturms auf und
speichert das Ergebnis in `result.png`; dafür braucht es das Gem
`chunky_png`. Dahinter sagst du, was es zeigen soll:

```bash
ruby run.rb energy
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, bricht `run.rb` noch ab.
<!-- /language -->
<!-- language: python -->
```bash_copy
mkdir -p ~/seam
cd ~/seam
wget ${web_root}/seam-carving/seam.py \
     ${web_root}/seam-carving/run.py \
     ${web_root}/seam-carving/lighthouse.png \
     ${web_root}/seam-carving/multisize.html
```

`seam.py` beginnt mit dem, was gegeben ist, darunter stehen die Funktionen,
die du schreibst. Ein Bild ist wie bei Image Quilting eine Liste von Zeilen,
jede Zeile eine Liste von Farben `[r, g, b]`. Gegeben sind `difference`, das
sagt, wie verschieden zwei Farben sind, und `box` für eine Maske:

<!-- page-code: own -->
```python
difference([200, 30, 30], [60, 120, 210])   # 140 + 90 + 180 = 410
maske = box(256, 200, 11, 80, 18, 152)      # Breite, Höhe, links, oben, rechts, unten
maske[100][14]                              # True
```

`run.py` ruft deine Funktionen mit dem Foto des Leuchtturms auf und
speichert das Ergebnis in `result.png`; Pillow ist im Workspace schon da.
Dahinter sagst du, was es zeigen soll:

```bash
python3 run.py energy
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, bricht `run.py` noch ab.
<!-- /language -->
<!-- language: dart -->
```bash_copy
mkdir -p ~/seam
cd ~/seam
wget ${web_root}/seam-carving/seam.dart \
     ${web_root}/seam-carving/run.dart \
     ${web_root}/seam-carving/pubspec.yaml \
     ${web_root}/seam-carving/lighthouse.png \
     ${web_root}/seam-carving/multisize.html
dart pub get
```

`seam.dart` beginnt mit dem, was gegeben ist, darunter stehen die
Funktionen, die du schreibst. Ein Bild (`Picture`) ist wie bei Image Quilting
eine Liste von Zeilen, jede Zeile eine Liste von Farben `[r, g, b]`; ein
`Grid` ist eine Liste von Zeilen mit ganzen Zahlen. Gegeben sind
`difference`, das sagt, wie verschieden zwei Farben sind, und `box` für eine
Maske (`Mask`):

<!-- page-code: own -->
```dart
difference([200, 30, 30], [60, 120, 210]);    // 140 + 90 + 180 = 410
final maske = box(256, 200, 11, 80, 18, 152); // Breite, Höhe, links, oben, rechts, unten
maske[100][14];                               // true
```

`run.dart` ruft deine Funktionen mit dem Foto des Leuchtturms auf und
speichert das Ergebnis in `result.png`; dafür braucht es das Paket `image`
aus `pubspec.yaml`, und `dart pub get` holt es. Dahinter sagst du, was es
zeigen soll:

```bash
dart run run.dart energy
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, bricht `run.dart` noch ab.
<!-- /language -->
<!-- language: javascript -->
```bash_copy
mkdir -p ~/seam
cd ~/seam
wget ${web_root}/seam-carving/seam.js \
     ${web_root}/seam-carving/index.html \
     ${web_root}/seam-carving/viewer.js \
     ${web_root}/seam-carving/lighthouse.png \
     ${web_root}/seam-carving/multisize.html
```

`seam.js` beginnt mit dem, was gegeben ist, darunter stehen die Funktionen,
die du schreibst. Ein Bild ist wie bei Image Quilting ein Array von Zeilen,
jede Zeile ein Array von Farben `[r, g, b]`. Gegeben sind `difference`, das
sagt, wie verschieden zwei Farben sind, und `box` für eine Maske:

<!-- page-code: own -->
```js
difference([200, 30, 30], [60, 120, 210]);    // 140 + 90 + 180 = 410
const maske = box(256, 200, 11, 80, 18, 152); // Breite, Höhe, links, oben, rechts, unten
maske[100][14];                               // true
```

`index.html` zeigt das Foto und daneben, was deine Funktionen daraus machen;
oben wählst du, was.

_include(workspace#live-server)

Öffne `index.html` so in der Vorschau. Bevor du die ersten Funktionen
geschrieben hast, steht unter den Bildern eine Fehlermeldung.
<!-- /language -->

Das Foto ist 256 Pixel breit und 200 hoch, damit dein Programm schnell genug
ist. Ein Pixel liegt in Zeile `y` und Spalte `x`; `y` zählt von oben nach
unten, `x` von links nach rechts. Das Paper schreibt \\(i\\) für die Zeile und
\\(j\\) für die Spalte. Die Namen hinter `run` (in JS die Auswahl oben) sind:
`energy`, `columns` und `pixels` für die Energie, `seam`, `narrow` und
`lower` für die Nähte, `mast`, `seams`, `widen` und `back` für das Entfernen
und Einfügen, `index` für ein Bild, das sich jeder Breite anpasst, und
`forward` für das Kapitel über das Paper hinaus.

## Energie

### Wie wichtig ein Pixel ist

Abschnitt 3 beginnt mit der Frage, welche Pixel man entfernen soll, und
antwortet: solche, die zu ihrer Umgebung passen. Gleichung (1) misst das mit
der Energie

$$e\_1(\mathbf{I}) = \left|\frac{\partial}{\partial x}\mathbf{I}\right| + \left|\frac{\partial}{\partial y}\mathbf{I}\right|$$

Die beiden Brüche heißen Ableitungen und sagen, wie stark sich das Bild
\\(\mathbf{I}\\) nach rechts und nach unten ändert. Auf Pixeln ist das der
Unterschied zum rechten Nachbarn plus der Unterschied zum Nachbarn darunter,
mit `difference` über alle drei Kanäle.

_task(energie)

<!-- after: energie -->
<div class='gallery columns-2'>
<figure>
<img src='lighthouse.webp' alt='Das Foto: der rote Leuchtturm in den Dünen, links ein dünner Funkmast, hinten eine Wolkenbank, rechts ein Haus mit rotem Dach.'>
<figcaption>Das Foto</figcaption>
</figure>
<figure>
<img src='energy.webp' alt='Dasselbe Bild in Schwarz und Weiß: Der Himmel ist schwarz, der Umriss des Turms, des Hauses und des Masts ist weiß, die Wolken sind schwach grau umrandet, das Gras unten ist voller weißer Striche.'>
<figcaption>Die Energie, über 255 weiß</figcaption>
</figure>
</div>

Der Himmel ist fast schwarz: Dort ändert sich kaum etwas. Der Umriss des
Turms leuchtet, ebenso der dünne Mast und das Gras, in dem jeder Halm eine
Kante hat. In der Mitte von Figure 1 zeigt das Paper dasselbe für ein
anderes Foto.
<!-- /after -->

### Spalten und Pixel

Zwei der Strategien aus Figure 2 sind schnell gebaut, und beide zeigen, warum
es Nähte braucht. Bei (c) fallen die ganzen Spalten mit der kleinsten Energie
weg, bei (e) in jeder Zeile die Pixel mit der kleinsten Energie.

_task(pixel-vorhersage)

_task(einfach)

<!-- after: einfach -->
<div class='gallery columns-2'>
<figure>
<img src='columns.webp' alt='Das Foto 112 Spalten schmaler: Turm und Haus sind ganz, aber die Wolkenbank hat Stufen, wo eine Spalte fehlt.'>
<figcaption><code>columns</code>: 112 Spalten weniger</figcaption>
</figure>
<figure>
<img src='pixels.webp' alt='Das Foto 112 Pixel schmaler: Der Turm ist in viele waagerechte Streifen zerfallen, die gegeneinander verschoben sind, das Haus ist zerrissen, vom Mast sind nur Punkte übrig.'>
<figcaption><code>pixels</code>: 112 Pixel je Zeile weniger</figcaption>
</figure>
</div>

Ganze Spalten lassen den Turm in Ruhe, aber jede Spalte schneidet auch durch
die Wolken, und dort springt die Wolkenbank. Einzelne Pixel nehmen keine
Rücksicht auf die Zeile darüber: Jede Zeile verliert ihre Pixel in anderen Spalten,
und der Turm zerfällt in Streifen, das Zickzack aus Figure 2 (e). Eine Naht
liegt dazwischen: in jeder Zeile ein Pixel, aber zusammenhängend.
<!-- /after -->

## Nähte

### Die billigste Naht

Gleichung (2) sagt genau, was eine senkrechte Naht ist: für jede Zeile
\\(i\\) eine Spalte \\(x(i)\\), die sich von Zeile zu Zeile um höchstens 1
ändert. Ihre Kosten sind die Summe der Energie ihrer Pixel, und gesucht ist
die billigste, Gleichung (4). Es gibt viel zu viele Nähte, um alle
auszuprobieren, aber das Paper rechnet wie Efros und Freeman für ihren
Schnitt: Zeile für Zeile, mit dynamischer Programmierung. \\(M(i, j)\\) ist,
was die billigste Naht von oben bis zum Pixel in Zeile \\(i\\) und Spalte
\\(j\\) kostet:

$$M(i,j) = e(i,j) + \min \begin{cases} M(i-1,j-1) \\\\ M(i-1,j) \\\\ M(i-1,j+1) \end{cases}$$

<img class='drawing' src='kumuliert.svg' alt='Links eine Tabelle e mit fünf Zeilen und sechs Spalten: 3 5 2 6 4 7, 6 1 8 3 5 2, 4 7 2 9 1 6, 8 3 6 2 7 5, 5 9 1 4 8 3. Rechts die Tabelle M: 3 5 2 6 4 7, 9 3 10 5 9 6, 7 10 5 14 6 12, 15 8 11 7 13 11, 13 17 8 11 15 14. Grün markiert ist die billigste Naht, von oben nach unten in den Spalten 2, 1, 2, 3, 2, in beiden Tabellen in denselben Feldern. Darunter: Zeile 2, Spalte 2: 2 + min(3, 10, 5) = 5. Die Naht endet unten beim kleinsten Wert, 8, und geht von dort nach oben, immer zum kleinsten der Werte darüber.'>

_task(kumuliert)

_task(naht)

<!-- after: naht -->
<img class='full fit-width' src='seam.webp' alt='Das Foto mit einer roten Naht: Sie beginnt oben links von der Mitte im Himmel, schlängelt sich durch den Himmel nach unten, läuft dicht links am Turm vorbei durch die Wolken und dann durch das Gras zum unteren Rand.' style='max-width: 512px'>

Die erste Naht läuft durch den Himmel und unten durch das Gras, dicht am Turm
vorbei. Durch das Gras muss jede Naht, denn es reicht von links nach rechts;
sie sucht sich dort die Halme mit den kleinsten Kanten.
<!-- /after -->

### Schmaler

Abschnitt 4.1 macht ein Bild schmaler, indem es eine Naht nach der anderen
entfernt. Nach jeder Naht ändert sich die Energie dort, wo Pixel
zusammengerückt sind, darum rechnet man sie jedes Mal neu.

_task(entfernen)

_task(schmaler)

<!-- after: schmaler -->
<div class='gallery columns-2'>
<figure>
<img src='scaled.webp' alt='Das Foto auf 144 Pixel Breite zusammengedrückt: Der Leuchtturm ist dünn wie ein Bleistift, das Haus schmal und hoch.'>
<figcaption>Skaliert</figcaption>
</figure>
<figure>
<img src='narrow.webp' alt='Das Foto nach 112 Nähten, 144 Pixel breit: Der Leuchtturm und das Haus sind so breit wie im Foto, Himmel, Wolken und Gras sind schmaler, der Mast steht dichter am Turm.'>
<figcaption><code>narrow</code>: 112 Nähte weniger</figcaption>
</figure>
</div>

Beide Bilder sind 144 Pixel breit. Skaliert wird alles gleich viel schmaler,
auch der Turm. Mit Nähten behalten Turm und Haus ihre Breite, und der Himmel
zwischen ihnen schrumpft. Das ist Figure 5 im Paper. Schau dir den Fuß des
Turms genau an; darauf kommt das Kapitel nach dem Paper zurück.
<!-- /after -->

### Niedriger

Für waagerechte Nähte, Gleichung (3), schreibt das Paper nur, dass alles
ähnlich geht. Du musst dafür nichts neu schreiben: Dreht man das Bild, werden
waagerechte Nähte zu senkrechten.

_task(quer)

<!-- after: quer -->
<img class='full fit-width' src='lower.webp' alt='Das Foto 50 Pixel niedriger: Der Himmel über dem Turm ist kürzer, die Spitze des Turms reicht fast an den oberen Rand, der Turm selbst ist so hoch wie vorher.' style='max-width: 512px'>

Die 50 Zeilen kommen aus dem Himmel und dem Gras, der Turm bleibt so hoch,
wie er war.
<!-- /after -->
<!-- language: ruby -->
<!-- stage: stufen/seam-narrow.rb as seam.rb -->
<!-- /language -->
<!-- language: python -->
<!-- stage: stufen/seam-narrow.py as seam.py -->
<!-- /language -->
<!-- language: dart -->
<!-- stage: stufen/seam-narrow.dart as seam.dart -->
<!-- /language -->
<!-- language: javascript -->
<!-- stage: stufen/seam-narrow.js as seam.js -->
<!-- /language -->

## Entfernen und einfügen

### Wo ist der Mast?

Figure 12 im Paper heißt »find the missing shoe!«: Von zwei Schuhen auf einem
Foto ist einer verschwunden, und man sieht nicht, wo er war. Abschnitt 4.6
erklärt, wie: Pixel, die verschwinden sollen, bekommen eine sehr niedrige
Energie, und dann werden Nähte entfernt, bis keines mehr übrig ist. Jede Naht
läuft dabei durch das markierte Gebiet, weil das so billig ist. In deiner
Datei ist diese Energie <span class='code-language' data-language='ruby python javascript'><code>REMOVE</code></span><span class='code-language' data-language='dart'><code>remove</code></span>, minus eine Million.
Bei 200 Zeilen kostet eine Naht ohne markiertes Pixel höchstens
\\(200 \cdot 2 \cdot 765\\), also viel weniger, als ein einziges markiertes
Pixel spart.

_task(objekt)

<!-- after: objekt -->
<img class='full fit-width' src='mast.webp' alt='Das Foto ohne den Funkmast links: Wo er stand, sind Himmel, Wolken und Dünen, als hätte es ihn nie gegeben. Das Bild ist ein wenig schmaler.' style='max-width: 512px'>

Der Mast ist weg, und das Bild ist 8 Pixel schmaler: so viele Nähte
brauchte es, bis kein markiertes Pixel mehr übrig war. Das Rechteck darf
grob sein, solange der Mast ganz darin liegt.
<!-- /after -->

### Die ersten Nähte

Um ein Bild breiter zu machen, braucht das Paper die Nähte, die es beim
Schmalermachen entfernen würde, aber in den Spalten des ursprünglichen
Bildes. Nach der ersten Naht stimmt die Spaltennummer nicht mehr: Was rechts
von ihr lag, ist eine Spalte nach links gerückt. Ein Raster, das zu jedem
Pixel seine ursprüngliche Spalte kennt und mit dem Bild schmaler wird, löst
das.

<img class='drawing' src='spalten.svg' alt='Links ein Raster aus vier Zeilen und sechs Spalten, in jeder Zeile die Zahlen 0 bis 5, darüber places am Anfang. Orange markiert ist die erste Naht, in den Feldern 1, 2, 2, 1. Ein Pfeil zeigt nach rechts auf dasselbe Raster ohne die erste Naht, fünf Spalten breit: 0 2 3 4 5, 0 1 3 4 5, 0 1 3 4 5, 0 2 3 4 5. Grün markiert ist die zweite Naht, in den Spalten 2, 2, 3 und 3, dort stehen die Zahlen 3, 3, 4 und 4. Darunter: Die zweite Naht liegt im schmaleren Raster in den Spalten 2, 2, 3 und 3. Die Zahlen darin sind ihre Spalten im Bild vom Anfang: 3, 3, 4 und 4.'>

_task(erste-naehte)

<!-- after: erste-naehte -->
<img class='full fit-width' src='seams.webp' alt='Das Foto mit 50 roten Nähten. Sie laufen dicht nebeneinander durch Himmel und Gras, um den Turm und das Haus herum. Durch den Turm läuft keine.' style='max-width: 512px'>
<!-- /after -->

### Breiter

Abschnitt 4.3 macht ein Bild breiter, indem es Nähte verdoppelt.

_task(breiter-vorhersage)

<!-- after: breiter-vorhersage -->
<img class='full fit-width' src='repeat.webp' alt='Das Foto 64 Pixel breiter, links vom Turm ein breiter Streifen, in dem Wolken und Gras zu waagerechten Linien in die Länge gezogen sind.' style='max-width: 640px'>

Die verdoppelte Naht hat genauso wenig Energie wie das Original, und die
billigste Naht des breiteren Bildes liegt wieder dort. So wird ein einziger
Streifen immer breiter, Figure 8 (b). Das Paper verdoppelt deshalb
die ersten `k` Nähte, die es beim Schmalermachen entfernen würde, jede
einmal.
<!-- /after -->

_task(breiter)

<!-- after: breiter -->
<div class='gallery columns-2'>
<figure>
<img src='widen.webp' alt='Das Foto 64 Pixel breiter: Himmel, Wolken und Gras sind breiter, der Leuchtturm und das Haus sind so breit wie vorher.'>
<figcaption><code>widen</code>: 64 Nähte mehr</figcaption>
</figure>
<figure>
<img src='back.webp' alt='Das Foto in seiner ursprünglichen Breite, aber ohne den Funkmast.'>
<figcaption><code>back</code>: ohne Mast, wieder 256 Pixel breit</figcaption>
</figure>
</div>

Rechts ist der Mast entfernt und das Bild danach um genau die Nähte
verbreitert, die dabei weggefallen sind. Es hat wieder seine Größe, und
nichts verrät, dass dort ein Mast stand. Das Paper macht in Figure 12
dasselbe mit dem Schuh. Wer das Foto nicht kennt, findet nicht, was fehlt.
<!-- /after -->

## Ein Bild für jede Breite

Abschnitt 5 beginnt mit einer Webseite: Wer sie entwirft, weiß nicht, wie
breit sie auf einem Bildschirm sein wird, und kann das Bild nicht vorher
schmaler machen. Avidan und Shamir schreiben, dass ihr Programm 2,2 Sekunden
braucht, um ein Bild von 400 mal 500 Pixeln auf 100 mal 100 zu bringen: zu
langsam, um es beim Ziehen am Fenster neu zu rechnen.

Ihre Lösung rechnet einmal vorher. Die **Index-Karte** \\(V\\) hat für jedes
Pixel die Nummer der Naht, die es entfernt. Soll das Bild \\(m'\\) Pixel
breit werden statt \\(m\\), nimmt man aus jeder Zeile die Pixel, deren Index
mindestens \\(m - m'\\) ist. Weil jede Naht in jeder Zeile genau ein Pixel
hat, bleiben in jeder Zeile gleich viele übrig.

_task(index)

<!-- after: index -->
<img class='full fit-width' src='index-map.webp' alt='Das Foto in Grau, darüber 128 farbige Nähte, die ersten blau, die letzten rot, dazwischen violett. Sie laufen durch Himmel und Gras, die frühen blauen eher links und in der Mitte. Turm, Haus und Mast bleiben grau.' style='max-width: 512px'>

So sieht deine Index-Karte aus, gefärbt wie Figure 13 im Paper: die ersten
Nähte blau, die letzten der 128 rot, die Pixel, die keine davon entfernt,
grau. `multisize.html` holt sich die Index-Karte und zeigt den Leuchtturm in
jeder Breite von 128 bis 256 Pixeln, sofort, während du am Rahmen ziehst,
und darunter zum Vergleich skaliert. In Ruby, Python und Dart schreibt `run`
mit `index` die Karte in die Datei `index.json`, in JS rechnet die Seite sie
mit deinem `indexMap` selbst aus.
<!-- /after -->

<!-- language: ruby -->
_include(workspace#live-server)
<!-- /language -->
<!-- language: python -->
_include(workspace#live-server)
<!-- /language -->
<!-- language: dart -->
_include(workspace#live-server)
<!-- /language -->

Öffne `multisize.html` mit »Go Live« und zieh die Ecke des gestrichelten
Rahmens.

Breiter als das Foto kann die Index-Karte auch werden, mit negativen Nummern
für verdoppelte Nähte, wie das Paper am Ende von Abschnitt 5 beschreibt.
Für Breite und Höhe zugleich reicht das nicht: Eine waagerechte Naht kann
eine senkrechte zweimal kreuzen, und dann zerreißt sie deren Nummern. Wie
man das verhindert, steht im Anhang des Papers.
<!-- language: ruby -->
<!-- stage: stufen/seam-insert.rb as seam.rb -->
<!-- /language -->
<!-- language: python -->
<!-- stage: stufen/seam-insert.py as seam.py -->
<!-- /language -->
<!-- language: dart -->
<!-- stage: stufen/seam-insert.dart as seam.dart -->
<!-- /language -->
<!-- language: javascript -->
<!-- stage: stufen/seam-insert.js as seam.js -->
<!-- /language -->

## Vorwärts-Energie

### Der Knick im Turm

Ein Jahr nach dem Paper schrieben Michael Rubinstein, Ariel Shamir und Shai
Avidan ein zweites, »Improved Seam Carving for Video Retargeting« (SIGGRAPH
2008), über Nähte in Videos. In Abschnitt 5 zeigen sie einen Fehler des
ersten Papers, der auch in Fotos auftritt. Bei dir sieht man ihn am Turm.

_task(knick)

<!-- after: knick -->
<img class='full fit-width' src='notch-e1.webp' alt='Der Fuß des Leuchtturms nach 112 Nähten, vergrößert: Die linke Kante des Turms läuft gerade nach unten und springt kurz über den Wolken ein Stück nach links, so dass der Turm unten breiter ist als oben.' style='max-width: 192px'>

Die Energie aus Gleichung (1) fragt nur, wie sehr sich ein Pixel von seinem
rechten Nachbarn und dem darunter unterscheidet. Was nach dem Entfernen
nebeneinanderliegt, fragt sie nicht. Fallen in benachbarten Zeilen Pixel in
verschiedenen Spalten weg, rücken die Zeilen verschieden weit zusammen, und
eine Kante, die vorher gerade war, bekommt eine Stufe.
<!-- /after -->

### Was eine Naht anrichtet

Rubinstein, Shamir und Avidan nennen ihre Lösung **Forward Energy**, weil
sie vorausschaut: Ein Schritt der Naht kostet nicht die Energie seines
Pixels, sondern den Unterschied der Pixel, die durch ihn zu Nachbarn werden.
In ihrer Danksagung steht, dass die Idee von einer Bemerkung von Matthew
Brand kam. Lies Abschnitt 5.1 ihres
[Papers](https://people.csail.mit.edu/mrub/papers/vidret.pdf), mit Figure 7.
Kommt die Naht von links oben (L), von direkt darüber (U) oder von rechts
oben (R) zum Pixel \\(p\\) in Zeile \\(i\\) und Spalte \\(j\\), kostet das

$$\begin{aligned} C\_L(i,j) &= |I(i,j+1) - I(i,j-1)| \\\\ &\quad + |I(i-1,j) - I(i,j-1)| \\\\ C\_U(i,j) &= |I(i,j+1) - I(i,j-1)| \\\\ C\_R(i,j) &= |I(i,j+1) - I(i,j-1)| \\\\ &\quad + |I(i-1,j) - I(i,j+1)| \end{aligned}$$

<img class='drawing' src='vorwaerts.svg' alt='Drei kleine Raster aus zwei Zeilen und drei Spalten, oben a, b, c, unten d, p, e. Links, C L: a und p sind grau, sie fallen weg; eine rote Linie verbindet d und e, eine zweite b und d. Darunter: Betrag von e minus d plus Betrag von b minus d, Naht von a nach p. In der Mitte, C U: b und p sind grau, nur d und e sind rot verbunden; darunter Betrag von e minus d, Naht von b nach p. Rechts, C R: c und p sind grau, rot verbunden sind d und e und b und e; darunter Betrag von e minus d plus Betrag von b minus e, Naht von c nach p. Legende: grau, die Naht, p und ein Pixel darüber fallen weg; rot, neue Nachbarn, ihr Unterschied ist, was der Schritt kostet.'>

Fällt \\(p\\) weg, werden sein linker und sein rechter Nachbar, \\(d\\) und
\\(e\\), zu Nachbarn: Das kostet jeder Schritt. Kommt die Naht von links
oben, rückt außerdem \\(b\\) in der Zeile darüber nach links, über \\(d\\),
und auch dieser Unterschied kommt hinzu; von rechts oben ebenso mit \\(e\\).

_task(kosten)

### Vorwärts

Statt \\(e\\) plus das Kleinste von drei Werten ist \\(M\\) jetzt das Kleinste
von drei Summen: dem Wert links oben plus \\(C\_L\\), dem Wert darüber plus
\\(C\_U\\), dem Wert rechts oben plus \\(C\_R\\). Auch der Rückweg muss dann
dieselben Summen vergleichen.

_task(vorwaerts)

<!-- after: vorwaerts -->
<div class='gallery columns-2'>
<figure>
<img src='notch-e1.webp' alt='Der Fuß des Leuchtturms nach carve: Die linke Kante springt unten nach außen.'>
<figcaption>Mit der Energie aus Gleichung (1)</figcaption>
</figure>
<figure>
<img src='notch-forward.webp' alt='Der Fuß des Leuchtturms nach carveForward: Die linke Kante läuft gerade bis zum Boden.'>
<figcaption>Mit Vorwärts-Energie</figcaption>
</figure>
</div>

Mit Vorwärts-Energie läuft die Kante des Turms gerade bis auf die Düne. Das
Titelbild dieser Seite ist auch so gerechnet, mit 330 Nähten aus einem
größeren Foto. Dafür dauert es länger: In Python braucht `forward` mehr als
doppelt so lange wie `narrow`.
<!-- /after -->
<!-- language: ruby -->
<!-- stage: stufen/seam.rb as seam.rb -->
<!-- /language -->
<!-- language: python -->
<!-- stage: stufen/seam.py as seam.py -->
<!-- /language -->
<!-- language: dart -->
<!-- stage: stufen/seam.dart as seam.dart -->
<!-- /language -->
<!-- language: javascript -->
<!-- stage: stufen/seam.js as seam.js -->
<!-- /language -->

## Das Paper und was danach kam

### Was die Seite nur erzählt

- **Andere Energien** (Abschnitt 3.2): Avidan und Shamir haben auch die
  Entropie um ein Pixel ausprobiert, Kanten zwischen Gebieten, die ein
  Programm vorher eingeteilt hat, und Histogramme von Gradienten. Keine
  Energie passt zu allen Bildern; am besten gingen bei ihnen \\(e\_1\\) und
  \\(e\_{HoG}\\).
- **Die beste Reihenfolge** (Abschnitt 4.2): Soll ein Bild schmaler und
  niedriger werden, sucht eine Tabelle \\(T\\), wieder mit dynamischer
  Programmierung, in welcher Reihenfolge waagerechte und senkrechte Nähte
  am wenigsten kosten (Figure 7).
- **Inhalt vergrößern** (Abschnitt 4.4): Erst skaliert man das Bild größer,
  dann entfernt man Nähte, bis es wieder seine Größe hat. Was wichtig ist,
  wird dabei größer (Figure 9).
- **Im Gradientenbereich** (Abschnitt 4.5): Statt der Pixel entfernt man die
  Nähte aus ihren Unterschieden nach rechts und nach unten und setzt das Bild
  danach mit einer Poisson-Gleichung wieder zusammen, wie in [Poisson Image
  Editing](/poisson-image-editing).
- **Gesichter schützen** (Abschnitt 6): In Figure 14 läuft eine Naht durch
  ein Gesicht. Mit einem Programm, das Gesichter findet, und sehr hoher
  Energie dort bleibt es heil, so wie du mit `REMOVE` Pixel loswirst.
- **Wo es nicht geht** (Figure 16): Ein Bild ohne unwichtige Gebiete hat
  keine billigen Nähte, und manche Bilder sind so angeordnet, dass jede Naht
  durch etwas Wichtiges muss.

### Wo das Paper schweigt

Deine Datei hat einiges entschieden, was in keinem der beiden Paper steht:

- **Gleichstand:** Im Himmel haben viele Pixel dieselbe Energie, oft 0. Bei
  dir gewinnt immer die linke Spalte, damit alle Sprachen dieselben Nähte
  finden.
- **Der Rand bei der Energie:** In der letzten Spalte gibt es keinen rechten
  Nachbarn. Bei dir zählt dort der linke; mit 0 hätte die letzte Spalte
  weniger Energie, und die Nähte liefen am Rand entlang.
- **Breiter:** Abschnitt 4.3 mittelt eine verdoppelte Naht mit ihrem linken
  und ihrem rechten Nachbarn, Abschnitt 5 lässt sie, wie sie ist, und fügt
  den Mittelwert mit einem Nachbarn ein. Bei dir ist es der rechte.
- **Vorwärts-Energie:** Rubinstein, Shamir und Avidan sagen nicht, was für
  die erste Zeile gilt (bei dir \\(C\_U\\)), was am Rand gilt und wie man den
  Weg zurückfindet.

Wie viel der Rand ausmacht, zeigt ein Versuch:

_task(schweigt)

### Was danach kam

<div class='history' id='history-content-aware-scale'>
<p><strong>Content-Aware Scale</strong>, Photoshop CS4, 2008. Im Paper über Videos von 2008 steht Shai Avidan schon bei Adobe Systems; als die Arbeit begann, waren er und Ariel Shamir bei MERL. Adobe erwarb von MERL eine Lizenz für Seam Carving und baute es in Photoshop CS4 ein, als »Content-Aware Scale«. Eine Besprechung vom November 2008 erwähnt, dass man dort Hauttöne schützen kann, damit keine Naht durch einen Menschen läuft. Weil die Lizenz nicht exklusiv war, kann man Nähte auch in GIMP mit dem Plug-in Liquid Rescale entfernen und in ImageMagick mit <code>-liquid-rescale</code>. Probier es mit einem eigenen Foto aus, nach den <a href='https://usage.imagemagick.org/resize/#liquid-rescale'>Beispielen von ImageMagick</a>.</p>
</div>

Im Paper von 2008 werden aus Nähten in Videos Flächen, die durch alle
Bilder des Films zugleich laufen, damit eine Naht nicht von Bild zu Bild
springt. Dafür reicht dynamische Programmierung nicht mehr, und Rubinstein,
Shamir und Avidan suchen die Flächen mit Graph Cuts, einem Verfahren aus der
Graphentheorie.

_task(steckbrief)

## Üben und knobeln

_task(reihenfolge)

Probier auch Figure 14 aus: Schreib eine Funktion, die wie `carve` Nähte
entfernt, aber eine Maske für Pixel bekommt, die bleiben sollen, mit einer
sehr hohen Energie. Leg sie um den Leuchtturm und mach das Bild so schmal,
dass sonst Nähte durch ihn laufen würden.

_task(eigene)

## Wie geht es weiter?

Das war das letzte Paper der Reihe: acht Paper aus fünfundzwanzig Jahren,
von Median Cut 1982 bis zu den Nähten 2007, gelesen und nachgebaut. Such dir
das nächste selbst: Bei [Google Scholar](https://scholar.google.com) steht
unter jedem Paper, wer es zitiert, und unter Seam Carving findest du die
Paper, die darauf aufbauen, darunter das über Videos von 2008. Wie man sie findet und liest, steht auf der Seite
[Ein Paper lesen](/reference/papers).
