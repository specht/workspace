<div class='meta'>
image: teaser.webp
image_alt: "Drei Streifen übereinander: eine rote Ziegelmauer mit hellen Fugen, bunte Kiesel und geröstete Kaffeebohnen. Links in jedem Streifen ein Stück Foto, rechts davon, hinter einer dünnen weißen Linie, geht es ohne sichtbare Kante weiter."
kind: projekt
languages: [ruby, python, dart, javascript]
language: Ruby / Python / Dart / JS
duration: 3 Doppelstunden
curriculum: "Oberstufe: Vertiefung Computergrafik (Texturen aus Beispielen, nahtlose Kacheln), Algorithmen und Datenstrukturen (dynamische Programmierung)"
topics: [computergrafik, bildalgorithmen]
requires: [median-cut-dithering]
reference: [papers, css, workspace]
</div>

<div
    class="autotoc-secondary-trigger"
    data-title="Auf dieser Seite"
    data-levels="h2,h3">
</div>

# Image Quilting

<p class='abstract'>
Aus einem kleinen Foto einer Mauer soll eine große Mauer werden, ohne dass man sieht, wo sich etwas wiederholt. 2001 zeigten Alexei Efros und William Freeman, dass das mit erstaunlich wenig Code geht: Man setzt Blöcke aus dem Foto zusammen wie die Flicken einer Steppdecke, eines Quilts, und schneidet jeden entlang der Stelle zu, an der er am besten zu seinen Nachbarn passt. Du liest ihr Paper, baust den Quilt Schritt für Schritt nach und machst am Ende Kacheln daraus, die sich ohne Naht aneinanderlegen lassen.
</p>

<img class='full fit-width' src='teaser.webp' alt='Drei Streifen übereinander: eine rote Ziegelmauer mit hellen Fugen, bunte Kiesel und geröstete Kaffeebohnen. Links in jedem Streifen ein Stück Foto, rechts davon, hinter einer dünnen weißen Linie, geht es ohne sichtbare Kante weiter.'>

<p class='small text-body-secondary'>Links der weißen Linie die Fotos, rechts mit Image Quilting aus ihnen fortgesetzt. Fotos: Marek Ślusarczyk (Tupungato), 2008, CC BY 3.0 (<a href='https://commons.wikimedia.org/wiki/File:087_Red_brick_wall_background,_brick_wall_texture_free_photo_with_attribution.jpg'>Mauer</a>); Quim Gil, 2015, CC0 (<a href='https://commons.wikimedia.org/wiki/File:Pebbles_in_Rethymno%27s_beach.jpg'>Kiesel</a>); Andreas Poike, 2014, CC BY 2.0 (<a href='https://commons.wikimedia.org/wiki/File:Roasted_coffee_beans_(14562943389).jpg'>Kaffeebohnen</a>), jeweils zugeschnitten.</p>

## Der Fund

In jedem Streifen oben ist nur das linke Stück fotografiert. Alles rechts der
weißen Linie hat ein Programm gebaut, und zwar nur aus dem Stück links
daneben. Trotzdem stößt nirgends eine Kante aneinander, die Fugen der Mauer
laufen weiter, und die Kiesel sind ganze Kiesel.

Wer ein Spiel baut oder eine Website gestaltet, braucht solche Flächen
ständig: eine Wand, einen Weg, einen Hintergrund. Ein Foto ist aber immer zu
klein, und legt man es mehrmals nebeneinander, sieht man es.

_task(vorhersage)

<!-- after: vorhersage -->
Die erste Antwort ist die Idee des Papers. Legt man das Foto mehrmals
nebeneinander, sieht man es in regelmäßigen Abständen wieder, und dort, wo
seine Ränder aneinanderstoßen, eine Kante. Zufällige Stücke passen nicht
zueinander, und Weichzeichnen macht aus einer Kante nur eine unscharfe Kante.
<!-- /after -->

## Das Paper

<div class='book'>
<i class='bi bi-file-earmark-text'></i>
<p><strong>Image Quilting for Texture Synthesis and Transfer</strong>, Alexei A. Efros und William T. Freeman, SIGGRAPH 2001. Neue Textur aus Blöcken eines Fotos, die im überlappenden Rand zu ihren Nachbarn passen und entlang des billigsten Schnitts zusammengesetzt werden; dazu Textur, die einem anderen Bild folgt: <a href='https://people.eecs.berkeley.edu/~efros/research/quilting.html'>auf der Seite von Efros</a>, mit dem PDF, und <a href='https://doi.org/10.1145/383259.383296'>bei der ACM</a>.</p>
</div>

Alexei Efros forschte an der University of California in Berkeley. Das
Paper entstand in einem Sommer, in dem er als Praktikant bei Mitsubishi
Electric Research Laboratories (MERL) in Cambridge, Massachusetts, arbeitete;
William Freeman forschte dort. Zwei Jahre vorher hatte Efros mit Thomas K. Leung
ein Verfahren veröffentlicht, das Textur Pixel für Pixel wachsen lässt: Für
jedes neue Pixel durchsucht es das ganze Foto nach Stellen, deren Umgebung
passt. Das sah gut aus, war aber sehr langsam.

Lies das Paper im ersten Durchgang, wie auf der Seite
[Ein Paper lesen](/reference/papers#der-erste-durchgang-ueberfliegen): Abstract,
Introduction, die Bilder, Abschnitt 2 und den Schluss. Es hat nur sechs
Seiten, und Abschnitt 2 ist der Kern.

_task(motivation)

Abschnitt 3 macht aus dem Verfahren noch etwas anderes: Textur, die einem
zweiten Bild folgt. In Figure 1 ist ein Gesicht aus Reis gelegt. Davon
erzählt diese Seite weiter unten; du baust Abschnitt 2 nach, und am Ende
etwas, das nicht im Paper steht.

## Einrichten

Leg im Terminal einen Ordner an und hol die Dateien, mit denen du arbeitest:

<!-- language: ruby -->
```bash_copy
mkdir -p ~/quilt
cd ~/quilt
wget ${web_root}/image-quilting/quilting.rb \
     ${web_root}/image-quilting/run.rb \
     ${web_root}/image-quilting/bricks.png \
     ${web_root}/image-quilting/pebbles.png \
     ${web_root}/image-quilting/coffee.png
gem install chunky_png
```

`quilting.rb` beginnt mit dem, was gegeben ist: ein Zufall, ein schwarzes
Bild, das Kopieren eines Blocks ins Bild und die Ecken aller Blöcke im Foto,
die infrage kommen. Darunter stehen die Funktionen, die du schreibst. Eine
Farbe ist ein Array aus drei Zahlen von 0 bis 255, ein Bild ein Array von
Zeilen, jede Zeile ein Array von Farben:

<!-- page-code: own -->
```ruby
bild = [[[255, 0, 0], [0, 0, 255]],
        [[0, 0, 0], [255, 255, 255]]]   # zwei Zeilen mit je zwei Pixeln
bild[1][0]                              # Zeile 1, Spalte 0: [0, 0, 0]
```

`run.rb` liest ein Foto (`bricks`, `pebbles` oder `coffee`), ruft deine
Funktionen auf und speichert das Ergebnis in `result.png`; dafür braucht es
das Gem `chunky_png`. Dahinter sagst du, wie: `random`, `quilt` oder
`seamless`:

```bash
ruby run.rb bricks random
```

Öffne `result.png` im Explorer links mit einem Klick. Ein Quilt der Mauer
dauert in Ruby etwa sechs Sekunden. Bevor du die ersten Funktionen
geschrieben hast, bricht `run.rb` noch ab.
<!-- /language -->
<!-- language: python -->
```bash_copy
mkdir -p ~/quilt
cd ~/quilt
wget ${web_root}/image-quilting/quilting.py \
     ${web_root}/image-quilting/run.py \
     ${web_root}/image-quilting/bricks.png \
     ${web_root}/image-quilting/pebbles.png \
     ${web_root}/image-quilting/coffee.png
```

`quilting.py` beginnt mit dem, was gegeben ist: ein Zufall, ein schwarzes
Bild, das Kopieren eines Blocks ins Bild und die Ecken aller Blöcke im Foto,
die infrage kommen. Darunter stehen die Funktionen, die du schreibst. Eine
Farbe ist eine Liste aus drei Zahlen von 0 bis 255, ein Bild eine Liste von
Zeilen, jede Zeile eine Liste von Farben:

<!-- page-code: own -->
```python
bild = [[[255, 0, 0], [0, 0, 255]],
        [[0, 0, 0], [255, 255, 255]]]   # zwei Zeilen mit je zwei Pixeln
bild[1][0]                              # Zeile 1, Spalte 0: [0, 0, 0]
```

`run.py` liest ein Foto (`bricks`, `pebbles` oder `coffee`), ruft deine
Funktionen auf und speichert das Ergebnis in `result.png`; Pillow ist im
Workspace schon da. Dahinter sagst du, wie: `random`, `quilt` oder
`seamless`:

```bash
python3 run.py bricks random
```

Öffne `result.png` im Explorer links mit einem Klick. Ein Quilt der Mauer
dauert in Python etwa sieben Sekunden. Bevor du die ersten Funktionen
geschrieben hast, bricht `run.py` noch ab.
<!-- /language -->
<!-- language: dart -->
```bash_copy
mkdir -p ~/quilt
cd ~/quilt
wget ${web_root}/image-quilting/quilting.dart \
     ${web_root}/image-quilting/run.dart \
     ${web_root}/image-quilting/pubspec.yaml \
     ${web_root}/image-quilting/bricks.png \
     ${web_root}/image-quilting/pebbles.png \
     ${web_root}/image-quilting/coffee.png
dart pub get
```

`quilting.dart` beginnt mit dem, was gegeben ist: ein Zufall, ein schwarzes
Bild, das Kopieren eines Blocks ins Bild und die Ecken aller Blöcke im Foto,
die infrage kommen. Darunter stehen die Funktionen, die du schreibst. Eine
Farbe (`Color`) ist eine Liste aus drei Zahlen von 0 bis 255, ein Bild
(`Picture`) eine Liste von Zeilen, jede Zeile eine Liste von Farben:

<!-- page-code: own -->
```dart
final Picture bild = [[[255, 0, 0], [0, 0, 255]],
                      [[0, 0, 0], [255, 255, 255]]];   // zwei Zeilen mit je zwei Pixeln
bild[1][0];                                            // Zeile 1, Spalte 0: [0, 0, 0]
```

`run.dart` liest ein Foto (`bricks`, `pebbles` oder `coffee`), ruft deine
Funktionen auf und speichert das Ergebnis in `result.png`; dafür braucht es
das Paket `image` aus `pubspec.yaml`, und `dart pub get` holt es. Dahinter
sagst du, wie: `random`, `quilt` oder `seamless`:

```bash
dart run run.dart bricks random
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, bricht `run.dart` noch ab.
<!-- /language -->
<!-- language: javascript -->
```bash_copy
mkdir -p ~/quilt
cd ~/quilt
wget ${web_root}/image-quilting/quilting.js \
     ${web_root}/image-quilting/index.html \
     ${web_root}/image-quilting/viewer.js \
     ${web_root}/image-quilting/bricks.png \
     ${web_root}/image-quilting/pebbles.png \
     ${web_root}/image-quilting/coffee.png
```

`quilting.js` beginnt mit dem, was gegeben ist: ein Zufall, ein schwarzes
Bild, das Kopieren eines Blocks ins Bild und die Ecken aller Blöcke im Foto,
die infrage kommen. Darunter stehen die Funktionen, die du schreibst. Eine
Farbe ist ein Array aus drei Zahlen von 0 bis 255, ein Bild ein Array von
Zeilen, jede Zeile ein Array von Farben:

<!-- page-code: own -->
```js
const bild = [[[255, 0, 0], [0, 0, 255]],
              [[0, 0, 0], [255, 255, 255]]];   // zwei Zeilen mit je zwei Pixeln
bild[1][0];                                    // Zeile 1, Spalte 0: [0, 0, 0]
```

`index.html` zeigt ein Foto und daneben, was deine Funktionen daraus machen:
oben wählst du das Foto, das Verfahren (`random`, `quilt` oder `seamless`)
und die Größe der Blöcke.

_include(workspace#live-server)

Öffne `index.html` so in der Vorschau. Bevor du die ersten Funktionen
geschrieben hast, steht unter den Bildern eine Fehlermeldung.
<!-- /language -->

Die drei Fotos sind klein, 120 Pixel breit, damit dein Programm schnell
genug ist. Ein Pixel liegt in Zeile `y` und Spalte `x`; `y` zählt von oben
nach unten, `x` von links nach rechts.

Hinter dem Verfahren kannst du noch die Größe der Blöcke angeben (bei der
Mauer sonst 24), die Zahl der Blöcke je Zeile (sonst 8) und eine Zahl für den
Zufall (sonst 1), etwa `bricks quilt 8 24 2`; in JS stehen dafür Felder oben
auf der Seite. Bei `quilt` und `seamless` liegt das Ergebnis außerdem viermal
nebeneinander in `tiles.png`, zwei mal zwei; in JS zeigt das Häkchen »zwei
mal zwei nebeneinander« dasselbe.

## Der Quilt

### Blöcke aus dem Foto

Ein Block ist ein Quadrat aus dem Foto, zum Beispiel 24 mal 24 Pixel. Der
einfachste Quilt nimmt Blöcke an zufälligen Stellen und legt sie
nebeneinander, ohne zu wählen. Das ist Figure 2 (a) im Paper.

_task(block)

<!-- after: block -->
<img class='full fit-width' src='random.webp' alt='Eine Mauer aus 64 quadratischen Stücken, acht mal acht: In jedem Stück sind Ziegel und Fugen, aber von Stück zu Stück springen die Fugen nach oben oder unten, und man sieht die Kanten aller Quadrate.' style='max-width: 480px'>

Jeder Block für sich ist ein Stück Mauer. Zusammen ist es keine: Die Fugen
springen an jeder Kante, und man sieht das Raster der Quadrate. Efros und
Freeman schreiben, dass man das auch durch Glätten an den Kanten nicht
loswird.
<!-- /after -->

### Blöcke, die passen

Jetzt überlappen sich die Blöcke. Ein neuer Block liegt mit einem schmalen
Streifen über dem Block links daneben und mit einem zweiten über dem Block
darüber. Wie gut er passt, sagt der Fehler in diesen Streifen: Für jedes
Pixel, wie verschieden es von dem ist, was schon im Bild liegt, und alles
zusammengezählt. Efros und Freeman nehmen dafür die L2-Norm, die Summe der
Quadrate der Unterschiede; ihr Streifen ist ein Sechstel so breit wie ein
Block.

<img class='drawing' src='ueberlappung.svg' alt='Vier blaue Quadrate, Blöcke, die schon liegen: drei in der oberen Reihe, eins links darunter. Sie überlappen sich in schmalen Streifen. Ein orangefarbenes Quadrat, der neue Block, liegt rechts unten mit einem Streifen über Block 4 links und einem Streifen über Block 2 oben. Die beiden Streifen sind hellorange, die Ecke, in der sie sich treffen, ist dunkler: Sie liegt unter 1, 2 und 4 und wird nur einmal gezählt.'>

_task(abstand)

_task(links)

_task(oben)

Für jede Stelle im Bild bekommt so jeder Block aus dem Foto einen Fehler.
Den mit dem kleinsten zu nehmen, wäre naheliegend. Efros und Freeman nehmen
einen zufälligen unter allen, die fast so gut sind (Abschnitt 2.2): deren
Fehler höchstens das 1,1-Fache des kleinsten ist.

_task(auswahl)

Jetzt hast du alles für den Quilt aus Abschnitt 2.2, bis auf den Schnitt:
Blöcke Zeile für Zeile, jeder so gewählt, dass er zu seinen Nachbarn passt,
und ganz ins Bild gesetzt.

_task(quilt)

<!-- after: quilt -->
<img class='full fit-width' src='overlap.webp' alt='Ein Bild aus Kieseln, aus Blöcken zusammengesetzt. Die meisten Übergänge sind kaum zu sehen, aber an manchen Stellen ist ein Kiesel an einer geraden Kante abgeschnitten, und daneben beginnt ein anderer.' style='max-width: 480px'>

Das ist Figure 2 (b). Die Kiesel gehen jetzt fast überall ineinander über.
Aber an manchen Stellen ist ein Kiesel an einer geraden Linie abgeschnitten:
Dort endet der Streifen eines Blocks, und der nächste überdeckt ihn.
<!-- /after -->
<!-- language: ruby -->
<!-- stage: stufen/quilting-whole.rb as quilting.rb -->
<!-- /language -->
<!-- language: python -->
<!-- stage: stufen/quilting-whole.py as quilting.py -->
<!-- /language -->
<!-- language: dart -->
<!-- stage: stufen/quilting-whole.dart as quilting.dart -->
<!-- /language -->
<!-- language: javascript -->
<!-- stage: stufen/quilting-whole.js as quilting.js -->
<!-- /language -->

### Der billigste Schnitt

_task(wo-schneiden)

<!-- after: wo-schneiden -->
Efros und Freeman lassen den neuen Block dort beginnen, wo er sich am
wenigsten vom alten unterscheidet (Abschnitt 2.1). Dafür berechnen sie im
Streifen für jedes Pixel den Fehler, die Fehlerfläche `e`. Ein Schnitt läuft
von oben nach unten durch den Streifen, in jeder Zeile ein Pixel weit nach
links, geradeaus oder nach rechts, und kostet die Summe der Fehler, über die
er läuft. Gesucht ist der billigste.

Es gibt viel zu viele Wege, um alle auszuprobieren. Gleichung (1) rechnet Zeile für
Zeile: `E[i][j]` ist, was der billigste Weg von oben bis zum Pixel `[i][j]`
kostet. Das ist sein eigener Fehler plus der billigste der drei Wege, die
darüber enden. Diese Art zu rechnen, bei der jede Zeile die Ergebnisse der
Zeile davor benutzt, heißt **dynamische Programmierung**.

<img class='drawing' src='gleichung.svg' alt='Links eine Tabelle e mit fünf Zeilen und drei Spalten: 4 1 5, 2 6 3, 7 2 8, 3 9 1, 6 4 2. Rechts die Tabelle E: 4 1 5, 3 7 4, 10 5 12, 8 14 6, 14 10 8. Grün markiert ist der billigste Weg, von unten nach oben 8, 6, 5, 3, 1, in beiden Tabellen an denselben Stellen. Darunter: Zeile 3, Mitte: 2 + min(3, 7, 4) = 5. Der Weg endet unten beim kleinsten Wert, 8, und geht von dort nach oben, immer zum kleinsten der drei Felder darüber.'>
<!-- /after -->

_task(kumuliert)

_task(rueckweg)

Für den Streifen oben gilt dasselbe, nur liegt dort alles quer: Der Schnitt
läuft von links nach rechts. Dreht man den Streifen, so dass jede Spalte des
Blocks eine Zeile von `e` wird, rechnen `cumulative` und `cut` ohne
Änderung. Hat ein Block beide Streifen, kommt ein Pixel nur dann aus dem
neuen Block, wenn es rechts vom einen und unter dem anderen Schnitt liegt.

_task(naht)

<!-- after: naht -->
<div class='gallery columns-2'>
<figure>
<img src='overlap.webp' alt='Das Bild aus Kieseln mit ganzen Blöcken: An manchen Stellen ist ein Kiesel an einer geraden Kante abgeschnitten.'>
<figcaption>Ganze Blöcke, Figure 2 (b)</figcaption>
</figure>
<figure>
<img src='cut.webp' alt='Ein Bild aus Kieseln mit Blöcken, die entlang des Schnitts eingesetzt sind: Die Kiesel sind ganz, Kanten sieht man keine.'>
<figcaption>Entlang des Schnitts, Figure 2 (c)</figcaption>
</figure>
</div>

Der Schnitt läuft um die Kiesel herum, durch die Lücken zwischen ihnen. Die
geraden Kanten sind weg. Ab der zweiten Reihe von Blöcken wählt dein
Programm hier andere Blöcke als links, weil schon das Bild, mit dem es
vergleicht, ein anderes ist.
<!-- /after -->
<!-- language: ruby -->
<!-- stage: stufen/quilting-cut.rb as quilting.rb -->
<!-- /language -->
<!-- language: python -->
<!-- stage: stufen/quilting-cut.py as quilting.py -->
<!-- /language -->
<!-- language: dart -->
<!-- stage: stufen/quilting-cut.dart as quilting.dart -->
<!-- /language -->
<!-- language: javascript -->
<!-- stage: stufen/quilting-cut.js as quilting.js -->
<!-- /language -->

### Wie groß ein Block sein muss

Die Größe der Blöcke ist die einzige Zahl, die man nach Abschnitt 2.2 selbst
wählt. Ein Block muss groß genug sein, um die Strukturen der Textur zu
fassen, schreiben Efros und Freeman, aber klein genug, dass das Verfahren
entscheidet, wie sie zueinander liegen.

_task(kleine-bloecke)

<!-- after: kleine-bloecke -->
<img class='full fit-width' src='small-blocks.webp' alt='Die Mauer aus Blöcken von 8 Pixeln: Die Reihen der Ziegel laufen durch, aber viele Ziegel sind viel zu lang, und dazwischen sitzen winzige Stummel.' style='max-width: 480px'>

Die Reihen laufen durch, denn jeder kleine Block passt gut zu seinen
Nachbarn. Aber kein Block weiß mehr, wo ein Ziegel aufhört: Manche Ziegel
werden viel zu lang, andere sind nur kurze Stummel. Mit der Blockgröße 24
fasst jeder Block einen ganzen Ziegel.
<!-- /after -->

Abschnitt 2.3 nennt die beiden häufigsten Fehler: zu viel Wiederholung und
Übergänge, die nicht passen. Beides kommt meist daher, dass das Foto zu
wenig Abwechslung enthält. Im Titelbild oben siehst du die Wiederholung: Der
eine rote Kiesel aus dem Foto taucht rechts mehrmals auf.

## Nahtlos

Ein Hintergrund einer Website wiederholt ein kleines Bild, so oft es nötig
ist. Im Spiel liegt dieselbe Textur auf jeder Wand. Dein Quilt hat keine
Kanten zwischen seinen Blöcken. Wie sieht er aus, wenn er sich wiederholt?

_task(kacheln)

<!-- after: kacheln -->
<img class='full fit-width' src='tiles-quilt.webp' alt='Dieselbe Mauer viermal, zwei mal zwei: In der Mitte läuft eine senkrechte Kante von oben nach unten, an der die Ziegel nicht weitergehen, und eine waagerechte, an der die Fugen springen.' style='max-width: 560px'>

Innen passt jeder Block zu seinen Nachbarn. Aber der rechte Rand wurde nie
mit dem linken verglichen und der untere nie mit dem oberen: Wo die Kacheln
aneinanderstoßen, springen die Fugen.
<!-- /after -->

Der Quilt muss also um den Rand herum weitergehen, als wäre das Bild ein
Ring, und zwar in beide Richtungen. Die Blöcke der letzten Spalte ragen dann
rechts aus dem Bild und liegen dort über der ersten Spalte, die der letzten
Zeile über der ersten Zeile. Das Bild wird dafür um einen Streifen
schmaler und niedriger als bei `quilt`.

<img class='drawing' src='nahtlos.svg' alt='Ein Rechteck aus vier mal drei Feldern, das fertige Bild. Die Blöcke der letzten Spalte ragen rechts um einen orangefarbenen Streifen heraus, die der letzten Zeile unten. Ein Pfeil führt über das Bild vom rechten Streifen zum linken Rand, ein zweiter links am Bild vom unteren Streifen zum oberen Rand: Dort liegen sie, über der ersten Spalte und der ersten Zeile.'>

_task(ringsum)

_task(nahtlos)

<!-- after: nahtlos -->
<img class='full fit-width' src='tiles-seamless.webp' alt='Eine nahtlose Mauer viermal, zwei mal zwei: Die Fugen laufen überall durch, und man findet die Grenzen zwischen den vier Kacheln nicht.' style='max-width: 560px'>

Wo die vier Kacheln aneinanderstoßen, laufen die Fugen jetzt durch. Wer genau
hinschaut, erkennt nur, dass sich die Mauer wiederholt.
<!-- /after -->
<!-- language: ruby -->
<!-- stage: stufen/quilting.rb as quilting.rb -->
<!-- /language -->
<!-- language: python -->
<!-- stage: stufen/quilting.py as quilting.py -->
<!-- /language -->
<!-- language: dart -->
<!-- stage: stufen/quilting.dart as quilting.dart -->
<!-- /language -->
<!-- language: javascript -->
<!-- stage: stufen/quilting.js as quilting.js -->
<!-- /language -->

## Das Paper und was danach kam

### Texturen übertragen

Abschnitt 3 des Papers geht weiter. Ein Block soll nicht nur zu seinen
Nachbarn passen, sondern auch zu einem zweiten Bild: In Figure 1 sind helle
Blöcke aus Reis dort gewählt, wo ein Foto des Physikers Richard Feynman hell
ist, und dunkle dort, wo es dunkel ist. Der Fehler eines Blocks ist dann eine
gewichtete Summe aus beidem, mit einem Gewicht α. Efros und Freeman rechnen
drei bis fünf Durchgänge, jeden mit Blöcken, die um ein Drittel kleiner sind
als im Durchgang davor, und α steigt dabei von 0,1 bis 0,9: Zuerst zählt vor
allem das Bild, am Ende vor allem die Textur.

### Wo das Paper schweigt

Abschnitt 2 lässt einiges offen, und deine Datei hat sich jedes Mal für
etwas entschieden:

- **Die Kandidaten:** Im Paper kommen alle Blöcke des Fotos infrage, an jeder
  Stelle. Deine Datei nimmt nur jede zweite Stelle in x und y
  (`positions(sample, size, STRIDE)` mit `STRIDE = 2`), damit Python und Ruby
  schnell genug sind.
- **Die Ecke:** Hat ein Block beide Streifen, »treffen sich die Wege in der
  Mitte«, schreibt das Paper, ohne zu sagen, wie genau. Bei dir kommt ein
  Pixel nur aus dem neuen Block, wenn es hinter beiden Schnitten liegt.
- **Der Rand:** Nahtlose Kacheln kommen im Paper nicht vor; den Quilt um den
  Rand herum hast du selbst gebaut.

Und die Toleranz von 0,1 nennt das Paper, ohne zu sagen, warum.

_task(schweigt)

### Was danach kam

Zwei Jahre nach Image Quilting, 2003, zeigten Vivek
Kwatra und Kollegen an der Georgia Tech »Graphcut Textures«: Statt eines
Schnitts durch dynamische Programmierung finden sie die Naht mit einem
Verfahren auf Graphen, das in jeder Dimension funktioniert, auch für Videos,
in denen die Zeit die dritte Dimension ist.

<div class='history' id='history-content-aware-fill'>
<p><strong>Content-Aware Fill</strong>, Photoshop CS5, 2010. 2009 stellten Connelly Barnes, Eli Shechtman, Adam Finkelstein und Dan Goldman »PatchMatch« vor: ein Verfahren, das mit Zufall sehr schnell zu kleinen Stücken eines Bildes ähnliche Stücke findet. Damit lassen sich unter anderem Löcher in einem Bild füllen. Barnes hatte PatchMatch für seine Promotion erforscht, und Adobe nahm es als »Content-Aware Fill« in Photoshop CS5 auf. Photoshop CS5 erschien am 12. April 2010. Lies das <a href='https://gfx.cs.princeton.edu/pubs/Barnes_2009_PAR/'>Paper zu PatchMatch</a>.</p>
</div>

_task(steckbrief)

## Üben und knobeln

Die Kaffeebohnen sind schwerer als die Mauer: Die Bohnen sind klein, und
das Licht im Foto fällt nicht überall gleich. Probier `seamless` mit `coffee`
und verschiedenen Blockgrößen aus.

<img class='full fit-width' src='seamless-coffee.webp' alt='Kaffeebohnen, eine nahtlose Kachel viermal, zwei mal zwei: Die Bohnen gehen ohne Kanten ineinander über, aber man sieht, dass sich dieselben hellen Bohnen in einem Raster wiederholen.' style='max-width: 480px'>

Eine nahtlose Kachel kannst du gleich benutzen, als Hintergrund einer
Website: Wie das in CSS geht, steht unter [CSS](/reference/css).

_task(eigene)

## Wie geht es weiter?

Efros und Freeman sammeln auf ihrer [Seite zum Paper](https://people.eecs.berkeley.edu/~efros/research/quilting.html)
viele weitere Beispiele, auch Bilder zu Abschnitt 3. Wer Textur lieber aus
einer Formel baut statt aus einem Foto, findet das in
[Perlin Noise](/perlin-noise).
