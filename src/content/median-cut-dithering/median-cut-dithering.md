<div class='meta'>
image: teaser.webp
image_alt: "Eine Straße in Tokio bei Nacht, voller leuchtender Schilder in Rot, Gelb und Weiß mit japanischer Schrift, darunter viele Menschen. Die linke Hälfte ist das Foto, die rechte zeigt die Straße aus 16 Farben, die auf den Schildern als feine Punkte nebeneinander stehen."
kind: projekt
languages: [ruby, python, dart, javascript]
language: Ruby / Python / Dart / JS
duration: 4 Doppelstunden
curriculum: "Oberstufe: Vertiefung Computergrafik (Farbpaletten, Median Cut, Dithering), Algorithmen und Datenstrukturen (Sortieren, Teilen am Median)"
topics: [digitale-bilder, bildalgorithmen, darstellung]
requires: [kata-lists]
reference: [papers, farbraeume, workspace]
</div>

<div
    class="autotoc-secondary-trigger"
    data-title="Auf dieser Seite"
    data-levels="h2,h3">
</div>

# Median Cut und Dithering

<p class='abstract'>
1982 speicherten viele Bildspeicher für jedes Pixel nur 8 Bit: 256 Farben zugleich, und ein Foto hat Zehntausende. Welche nimmt man? Ein Student fand eine Antwort, und dieselbe Frage stellt sich bis heute bei jedem GIF. Du liest sein Paper im Original und baust nach, was darin steht: den Abstand zweier Farben, die häufigsten Farben, den Median Cut und das Dithering, bis eine Straße voller Leuchtschilder und ein Polarlicht mit 16 Farben fast wie das Foto aussehen.
</p>

<img class='full fit-width' src='teaser.webp' alt='Eine Straße in Tokio bei Nacht, voller leuchtender Schilder in Rot, Gelb und Weiß mit japanischer Schrift, darunter viele Menschen. Die linke Hälfte ist das Foto, die rechte zeigt die Straße aus 16 Farben, die auf den Schildern als feine Punkte nebeneinander stehen.'>

<p class='small text-body-secondary'>Foto: Basile Morin, 2019, CC BY-SA 4.0, zugeschnitten, rechts mit 16 Farben (<a href='https://commons.wikimedia.org/wiki/File:Colorful_neon_street_signs_in_Kabukich%C5%8D,_Shinjuku,_Tokyo.jpg'>Wikimedia Commons</a>)</p>

## Der Fund

Die rechte Hälfte des Bildes oben hat genau 16 Farben. Trotzdem leuchten die
Schilder rot, gelb und weiß, und du kannst ihre Schrift lesen. Wie wählt man
diese 16 Farben aus Zehntausenden, und wie werden aus 16 Farben die vielen
Töne der Nacht?

Diese Frage war 1982 keine Spielerei. Der Monitor selbst konnte jede Farbe
zeigen, er bekam ein analoges Signal. Knapp war der Speicher, aus dem das Bild
kam: der **Frame Buffer**. Viele speicherten für jedes Pixel nur eine Nummer
mit 8 Bit, von 0 bis 255, und eine Tabelle, die **Palette** (bei Heckbert
*colormap*), sagte, welche Farbe zu welcher Nummer gehört. Für 24 Bit je
Pixel, eine ganze Farbe, hätte es dreimal so viel Speicher gebraucht, und der
war teuer. Wer ein Foto zeigen wollte, musste also 256 Farben auswählen, und
jedes Pixel bekam die Nummer einer davon. Dasselbe tut heute jedes GIF, und jedes Bild im Stil alter
Spiele mit wenigen Farben.

Bevor du liest, wie es geht: Was meinst du?

_task(vorhersage)

<!-- after: vorhersage -->
Die dritte Antwort ist die Idee des Papers, das du gleich liest. Gleichmäßig
verteilte Farben verschwenden viele Plätze der Palette an Farben, die im Foto
gar nicht vorkommen. Die häufigsten Farben klingen gut, aber in einem Foto
bei Nacht sind das lauter fast gleiche dunkle Töne. Ob das stimmt,
probierst du selbst aus.
<!-- /after -->

## Das Paper

<div class='book'>
<i class='bi bi-file-earmark-text'></i>
<p><strong>Color Image Quantization for Frame Buffer Display</strong>, Paul Heckbert, Computer Graphics 16(3), SIGGRAPH ’82, 1982. Wie man aus den Farben eines Fotos eine Palette von 256 oder weniger Farben wählt, wie man jedes Pixel auf die nächste davon abbildet und wie Dithering die Stufen glättet: <a href='https://doi.org/10.1145/965145.801294'>frei bei der ACM</a>.</p>
</div>

Paul Heckbert schrieb das Paper am Computer Graphics Lab des New York
Institute of Technology. Den Kern, den **Median Cut**, hatte er schon zwei
Jahre vorher erfunden, als Student am Massachusetts Institute of Technology
(MIT): Das Paper zitiert dafür seine Abschlussarbeit von 1980, und im Dank am
Ende schreibt er, das meiste habe er als *undergraduate* am MIT gemacht.

Öffne das Paper und lies es zuerst so, wie die Seite
[Ein Paper lesen](/reference/papers#der-erste-durchgang-ueberfliegen) es für
den ersten Durchgang vorschlägt: Titel, Abstract, Introduction, die
Überschriften, die Bilder, den Schluss.

_task(phasen)

Eine Phase sagt, was zu tun ist, nicht wie: Phase 2 wählt die Farben der
Palette, und dafür beschreibt Heckbert gleich mehrere Verfahren, die du
nacheinander baust. Vorher erklärt er in der Introduction, wie viel Speicher
ein Farbbild braucht und warum das 1982 ein Problem war.

_task(bits)

Du baust Heckberts vier Phasen nicht in seiner Reihenfolge, sondern so, dass
du nach jedem Schritt ein Bild siehst: zuerst die nächste Farbe und das neu
gezeichnete Bild (seine Phasen 3 und 4), mit einer festen Palette aus acht
Farben; dann eine Palette aus dem Foto (Phasen 1 und 2); zuletzt das
Dithering, mit dem Heckbert Phase 4 verbessert.

## Einrichten

Leg im Terminal einen Ordner an und hol die beiden Fotos und die Dateien, mit
denen du arbeitest:

<!-- language: ruby -->
```bash_copy
mkdir -p ~/colors
cd ~/colors
wget ${web_root}/median-cut-dithering/street.png \
     ${web_root}/median-cut-dithering/aurora.png \
     ${web_root}/median-cut-dithering/quantize.rb \
     ${web_root}/median-cut-dithering/run.rb
gem install chunky_png
```

In `quantize.rb` stehen zehn leere Funktionen; die schreibst du. `run.rb`
liest ein Foto, ruft deine Funktionen auf und speichert, was herauskommt, in
`result.png`. Dafür braucht es das Gem `chunky_png`, das PNG-Bilder liest und
schreibt; es bleibt in deinem Workspace. Eine Farbe ist ein Array aus drei
Zahlen von 0 bis 255, Rot, Grün und Blau, und ein Bild eine Liste von Farben,
Zeile für Zeile:

<!-- page-code: own -->
```ruby
orange = [255, 128, 0]
bild = [[255, 128, 0], [0, 0, 0], [20, 20, 20], [255, 255, 255]]   # zwei Zeilen mit je zwei Pixeln
```

Ein Bild entsteht so, mit dem Foto, der Palette (`fixed`, `popularity` oder
`median_cut`), der Zahl der Farben und, wenn du willst, `dither`:

```bash
ruby run.rb street.png median_cut 16 dither
```

`run.rb` verkleinert das Foto vorher auf 500 Pixel Breite, damit es schneller
geht; mit 256 Farben und Dithering dauert es trotzdem etwa 20 Sekunden.

Öffne `result.png` im Explorer links mit einem Klick, das Foto daneben. Bevor
du die ersten Funktionen geschrieben hast, bricht `run.rb` noch ab.
<!-- /language -->
<!-- language: python -->
```bash_copy
mkdir -p ~/colors
cd ~/colors
wget ${web_root}/median-cut-dithering/street.png \
     ${web_root}/median-cut-dithering/aurora.png \
     ${web_root}/median-cut-dithering/quantize.py \
     ${web_root}/median-cut-dithering/run.py
```

In `quantize.py` stehen zehn leere Funktionen; die schreibst du. `run.py`
liest ein Foto mit Pillow, ruft deine Funktionen auf und speichert, was
herauskommt, in `result.png`. Eine Farbe ist eine Liste aus drei Zahlen von
0 bis 255, Rot, Grün und Blau, und ein Bild eine Liste von Farben, Zeile für
Zeile:

<!-- page-code: own -->
```python
orange = [255, 128, 0]
bild = [[255, 128, 0], [0, 0, 0], [20, 20, 20], [255, 255, 255]]   # zwei Zeilen mit je zwei Pixeln
```

Ein Bild entsteht so, mit dem Foto, der Palette (`fixed`, `popularity` oder
`median_cut`), der Zahl der Farben und, wenn du willst, `dither`:

```bash
python3 run.py street.png median_cut 16 dither
```

`run.py` verkleinert das Foto vorher auf 500 Pixel Breite, damit es schneller
geht; mit 256 Farben und Dithering dauert es trotzdem etwa 30 Sekunden.

Öffne `result.png` im Explorer links mit einem Klick, das Foto daneben. Bevor
du die ersten Funktionen geschrieben hast, bricht `run.py` noch ab.
<!-- /language -->
<!-- language: dart -->
```bash_copy
mkdir -p ~/colors
cd ~/colors
wget ${web_root}/median-cut-dithering/street.png \
     ${web_root}/median-cut-dithering/aurora.png \
     ${web_root}/median-cut-dithering/quantize.dart \
     ${web_root}/median-cut-dithering/run.dart \
     ${web_root}/median-cut-dithering/pubspec.yaml
dart pub get
```

In `quantize.dart` stehen zehn Funktionen, die noch einen Fehler werfen; die
schreibst du. `run.dart` liest ein Foto, ruft deine Funktionen auf und
speichert, was herauskommt, in `result.png`. Dafür braucht es das Paket
`image`, das in `pubspec.yaml` steht; `dart pub get` holt es. Eine Farbe ist
eine Liste aus drei Zahlen von 0 bis 255, Rot, Grün und Blau, und ein Bild
eine Liste von Farben, Zeile für Zeile:

<!-- page-code: own -->
```dart
final orange = [255, 128, 0];
final bild = [[255, 128, 0], [0, 0, 0], [20, 20, 20], [255, 255, 255]];   // zwei Zeilen mit je zwei Pixeln
```

Ein Bild entsteht so, mit dem Foto, der Palette (`fixed`, `popularity` oder
`medianCut`), der Zahl der Farben und, wenn du willst, `dither`:

```bash
dart run run.dart street.png medianCut 16 dither
```

Öffne `result.png` im Explorer links mit einem Klick, das Foto daneben. Bevor
du die ersten Funktionen geschrieben hast, bricht `run.dart` noch ab.
<!-- /language -->
<!-- language: javascript -->
```bash_copy
mkdir -p ~/colors
cd ~/colors
wget ${web_root}/median-cut-dithering/street.png \
     ${web_root}/median-cut-dithering/aurora.png \
     ${web_root}/median-cut-dithering/quantize.js \
     ${web_root}/median-cut-dithering/index.html \
     ${web_root}/median-cut-dithering/viewer.js
```

In `quantize.js` stehen zehn leere Funktionen; die schreibst du.
`index.html` ruft sie auf und zeigt neben dem Foto, was sie daraus machen:
Foto, Palette, Zahl der Farben und Dithering wählst du dort. Eine Farbe ist
ein Array aus drei Zahlen von 0 bis 255, Rot, Grün und Blau, und ein Bild
eine Liste von Farben, Zeile für Zeile:

<!-- page-code: own -->
```javascript
const orange = [255, 128, 0];
const bild = [[255, 128, 0], [0, 0, 0], [20, 20, 20], [255, 255, 255]];   // zwei Zeilen mit je zwei Pixeln
```

_include(workspace#live-server)

Öffne `index.html` so in der Vorschau. Die Seite meldet noch, dass
`redraw` nichts zurückgibt; das ändert sich gleich.
<!-- /language -->

Die beiden Fotos stammen von Wikimedia Commons: eine Straße im Viertel
Kabukichō in Tokio (Basile Morin, 2019, CC BY-SA 4.0) und ein Polarlicht über
dem Strand von Norderney (Stephan Sprinz, 2024, CC BY 4.0).

## Die nächste Farbe

### Der Abstand zweier Farben

Wenn ein Pixel eine Farbe bekommen soll, die nicht in der Palette steht,
nimmt man die, die ihr am nächsten liegt. Dafür braucht man einen Abstand
zweier Farben. Heckbert definiert ihn unter »Measuring Quantization Error«.
Lies den Abschnitt und schreib ihn als Funktion.

_task(abstand)

<img class='drawing' src='abstand.svg' alt='Ein Koordinatensystem mit Rot nach rechts und Grün nach oben. Zwei Farben als Punkte: a, fast schwarz, bei Rot 60 und Grün 50, und b, ein Ocker, bei Rot 220 und Grün 170. Zwischen ihnen ein rechtwinkliges Dreieck: waagerecht der Unterschied im Rot, 160, senkrecht der im Grün, 120, gestrichelt die Verbindung. Darunter: Blau ist gleich, also 0, und ohne Wurzel ist der Abstand 40.000.'>

Jede Farbe ist ein Punkt in einem Würfel aus Rot, Grün und Blau, und der
Abstand zweier Farben ist wie der zweier Punkte: drei Unterschiede, jeder im
Quadrat, zusammengezählt. Der Satz des Pythagoras würde danach noch die Wurzel
ziehen.

_task(wurzel)

### Die nächste Farbe und das ganze Bild

Mit dem Abstand findest du zu jeder Farbe die nächste aus der Palette. Heckbert
nennt das in Phase 3 eine Abbildung von jeder Farbe auf ihren Vertreter, \\(p(x)\\),
und in Phase 4 zeichnet er damit das Bild neu.

<img class='drawing' src='naechste.svg' alt='Links ein Orangebraun mit den Zahlen 200, 120, 60. Linien führen zu vier Farben einer Palette, mit ihrem Abstand: Schwarz 58.000, Rot 21.025, Gelb 24.850, Weiß 59.275. Rot hat den kleinsten Abstand und ist hervorgehoben.'>

Für eine Farbe heißt das: zu jeder Farbe der Palette den Abstand ausrechnen
und die mit dem kleinsten behalten. Ein Orangebraun wird so mit Schwarz, Rot,
Gelb und Weiß zu Rot.

_task(naechste)

Zeichnet man jedes Pixel des Fotos so neu, bleibt von seinen Zehntausenden
Farben nur übrig, was in der Palette steht.

_task(neu-zeichnen)

<img class='full fit-width' src='street-fixed.webp' alt='Die Straße in Tokio mit acht festen Farben: Die Schilder leuchten grell in Rot, Gelb, Weiß und Magenta, alles andere, Häuser, Straße und Menschen, ist schwarz.'>

Die feste Palette aus acht Farben, die Ecken des Farbwürfels (Schwarz, Weiß,
Rot, Grün, Blau, Gelb, Magenta, Cyan), zeigt, warum man die Palette nach dem
Foto wählen muss: Die Schilder leuchten noch, aber Häuser, Straße und
Menschen versinken im Schwarz, und das Polarlicht wird zu wenigen grellen
Flächen. Heckbert nennt das »uniform quantization« und zeigt
es in seinem dritten Bild.

## Eine Palette aus dem Foto

### Die häufigsten Farben

Das erste Verfahren im Paper ist das einfachste: die Farben zählen und die
häufigsten nehmen. Dieser **Popularity Algorithm** stammt nicht von Heckbert;
er nennt die Erfinder: Tom Boyle und Andy Lippman am MIT und Ephraim Cohen am
New York Institute of Technology, unabhängig voneinander 1978. Damit die Tabelle
der Farben nicht zu groß wird, nimmt Heckbert in Phase 1 von jeder der drei
Zahlen nur 5 der 8 Bit. Nebenbei werden so Farben, die sich kaum
unterscheiden, zusammen gezählt. Lies dazu »Phase 1« und »The Popularity Algorithm«.

<img class='drawing' src='grob.svg' alt='Ein Zahlenstrahl von 0 bis 40 mit großen Strichen bei 0, 8, 16, 24, 32 und 40. Bögen führen von 7 zu 0, von 13 zu 8, von 21 zu 16 und von 39 zu 32.'>

Mit 5 Bit bleiben von den 256 Werten jeder Zahl nur 32 übrig, jeder achte.
Alles dazwischen wird auf den nächsten kleineren abgerundet.

_task(grob)

Jetzt lassen sich die Farben zählen: Farben, die sich nur in den letzten drei
Bit unterscheiden, zählen als dieselbe.

_task(popularitaet)

_task(was-fehlt)

<!-- after: was-fehlt -->
Genau das schreibt Heckbert: Der Popularity Algorithm arbeite bei vielen
Bildern gut, versage aber bei Bildern mit vielen verschiedenen Farben und
wenn man wenige Farben verlangt, weniger als etwa 50; er übergehe oft Farben
in dünn besetzten Gegenden des Farbraums. Hier ist die
Nacht die dicht besetzte Gegend: Sie bekommt viele fast gleiche dunkle Töne,
und die Schilder gehen leer aus.

<img class='full fit-width' src='street-popularity.webp' alt='Die Straße in Tokio mit 16 Farben nach dem Popularity Algorithm: Alles ist in dunklen Braun- und Grautönen, auch die Schilder; man erkennt sie kaum noch.'>
<!-- /after -->

### Median Cut

Heckberts zweiter Algorithmus denkt sich die Farben als Punkte in einem
Würfel: Rot, Grün und Blau sind die drei Richtungen. Er packt alle Punkte in
eine Box und teilt sie immer wieder in zwei, so dass in beiden Hälften
gleich viele Punkte liegen. Jede Box bekommt am Ende eine Farbe der
Palette: den Mittelwert ihrer Punkte. So vertritt jede Farbe ungefähr gleich
viele Pixel des Fotos. Lies »The Median Cut Algorithm«.

_task(richtung)

<div class='gallery columns-3'>
<figure>
<img class='drawing' src='median-cut-1.svg' alt='600 Farben aus der Straße als farbige Punkte, Rot nach rechts, Grün nach oben. Die meisten liegen dicht gedrängt unten links: Schwarz und dunkle Töne. Von dort zieht ein Streifen schräg nach oben rechts zu Gelb und Weiß, und unten rechts liegen verstreut rote Punkte. Eine Box umfasst alle; ihr Mittelwert ist ein dunkles Braun.'>
<figcaption>Alle Farben in einer Box: Ihr Mittelwert wäre die einzige Farbe.</figcaption>
</figure>
<figure>
<img class='drawing' src='median-cut-2.svg' alt='Dieselben Punkte in zwei Boxen, getrennt in der Richtung Rot: eine kleine unten links mit den vielen dunklen Farben, eine große mit allem Hellen und Bunten. Ihre Mittelwerte sind fast Schwarz und ein mittleres Braun.'>
<figcaption>In Rot liegen die Punkte am weitesten auseinander: Dort teilt der erste Schnitt, am Median. Die Hälfte der Pixel ist fast schwarz.</figcaption>
</figure>
<figure>
<img class='drawing' src='median-cut-3.svg' alt='Dieselben Punkte in vier Boxen: zwei winzige unten links für Schwarz und sehr dunkle Töne, eine flache unten rechts für die roten und dunkelbraunen Farben, eine große oben rechts für Gelb, Weiß und alles Helle. Die Mittelwerte sind Schwarz, ein dunkles Grau, ein dunkles Rotbraun und ein helles Beige.'>
<figcaption>Jede Hälfte wird wieder geteilt. Die dunklen Töne bekommen kleine Boxen, alle hellen Schilder teilen sich eine große.</figcaption>
</figure>
</div>

Die Zeichnung zeigt nur zwei der drei Zahlen, Rot und Grün, damit sich die
Boxen nicht überdecken; dein Programm teilt in allen drei. Du baust den
Median Cut in vier Funktionen: die Richtung, das Teilen, die Farbe einer
Box und das Ganze.

_task(laengste-seite)

Kennt man die längste Seite, sortiert man die Farben nach dieser Zahl und
schneidet die Liste in der Mitte durch, am Median. So liegen in beiden Hälften
gleich viele Farben, auch wenn die eine Hälfte einen viel kleineren Teil des
Würfels ausfüllt.

<img class='drawing' src='teilen.svg' alt='Oben sechs Farben in zufälliger Reihenfolge mit ihrem Rotwert: 30, 240, 90, 200, 150, 250; Rot reicht von 30 bis 250, die längste Seite. Darunter dieselben sechs nach Rot sortiert, 30, 90, 150, 200, 240, 250, und eine rote gestrichelte Linie in der Mitte zwischen 150 und 200: links die untere, rechts die obere Hälfte.'>

_task(teilen)

Jede Box wird am Ende eine Farbe der Palette. Welche? Die, die ihre Farben im
Mittel am besten vertritt.

_task(mittelwert)

Jetzt fehlt nur noch, die Box immer wieder zu teilen, bis es so viele sind,
wie die Palette Farben haben soll.

_task(median-cut)

<img class='full fit-width' src='street-median-cut.webp' alt='Die Straße in Tokio mit 16 Farben nach Median Cut: Die Schilder leuchten rot, gelb und weiß, die Häuser und Menschen sind in dunklen Braun- und Grautönen zu erkennen. Nur feine Abstufungen fehlen.'>

Mit denselben 16 Farben wie beim Popularity Algorithm leuchten die Schilder
wieder. Probier jetzt das zweite Foto.

_task(streifen)

<!-- after: streifen -->
Selbst mit 256 Farben bleiben im Polarlicht einige Streifen. Jede Farbe der
Palette deckt eine ganze Gegend des Farbraums ab, und wo der Himmel ganz
langsam von Violett zu Grün übergeht, springen alle Pixel an derselben Stelle
zur nächsten Farbe. Mehr Farben machen die Streifen schmaler, aber sie
verschwinden nicht.

<img class='full fit-width' src='aurora-median-cut.webp' alt='Das Polarlicht mit 16 Farben nach Median Cut: Der Himmel besteht aus breiten, scharf begrenzten Flächen in Violett, Magenta, Rosa und Ocker, wo im Foto weiche Übergänge waren.'>
<!-- /after -->

## Dithering

Die Streifen im Polarlicht entstehen, weil jedes Pixel für sich die nächste
Farbe nimmt. Heckbert empfiehlt dagegen ein Verfahren von
Robert Floyd und Louis Steinberg (1975): Der Fehler, den jedes Pixel macht,
weil seine Farbe nicht genau in der Palette steht, wird auf die Nachbarn
verteilt, die noch kommen. Ist ein Pixel zu dunkel geraten, werden die
nächsten etwas heller, und aus der Nähe betrachtet mischt das Auge die
Punkte zur richtigen Farbe. Das heißt **Dithering**.

Heckbert zeigt den Ablauf auf Seite 303 als Pseudocode. Lies ihn genau: Wohin
geht welcher Teil des Fehlers?

_task(dither)

Mach das Polarlicht noch einmal mit Median Cut, 16 Farben und Dithering. Die
Streifen verschwinden, und an ihrer Stelle stehen feine Punkte.

<img class='full fit-width' src='aurora-dither.webp' alt='Das Polarlicht mit denselben 16 Farben und Dithering: Die Übergänge im Himmel sind wieder weich, aus der Nähe sieht man feine Punkte in zwei Farben nebeneinander.'>

<!-- language: ruby -->
<!-- stage: stufen/quantize-unclamped.rb as quantize.rb -->
<!-- /language -->
<!-- language: python -->
<!-- stage: stufen/quantize-unclamped.py as quantize.py -->
<!-- /language -->
<!-- language: dart -->
<!-- stage: stufen/quantize-unclamped.dart as quantize.dart -->
<!-- /language -->
<!-- language: javascript -->
<!-- stage: stufen/quantize-unclamped.js as quantize.js -->
<!-- /language -->

## Das Paper und was danach kam

### Wo das Paper schweigt

Ein Paper beschreibt ein Verfahren nie ganz. Beim Nachbauen musstest du
mehrmals selbst entscheiden: was bei zwei gleich nahen Farben passiert, wie
die Hälften bei einer ungeraden Zahl verteilt werden, was über den Rand des
Bildes fällt. Zwei Stellen sind wichtiger.

#### Welche Box als nächste?

_task(welche-schachtel)

#### Die Schlieren

Heckbert ahnt selbst, wo Dithering an seine Grenze kommt: Es funktioniere nur,
wenn sich jede Farbe des Fotos aus Farben der Palette mischen lässt, und wie
man das sicherstellt, verdiene weitere Forschung. Mit 4 Farben siehst du, was
sonst passiert.

_task(klemmen)

<!-- language: ruby -->
<!-- stage: stufen/quantize.rb as quantize.rb -->
<!-- /language -->
<!-- language: python -->
<!-- stage: stufen/quantize.py as quantize.py -->
<!-- /language -->
<!-- language: dart -->
<!-- stage: stufen/quantize.dart as quantize.dart -->
<!-- /language -->
<!-- language: javascript -->
<!-- stage: stufen/quantize.js as quantize.js -->
<!-- /language -->

### Was danach kam

Fünf Jahre nach dem Paper, 1987, brachte der Onlinedienst CompuServe das
Bildformat **GIF** heraus: höchstens 256 Farben je Bild, mit einer eigenen
Palette für jedes. Wer ein Foto als GIF speichert, braucht seitdem genau das,
was Heckbert beschreibt: eine Palette aus dem Foto und, wenn sie nicht reicht,
Dithering.

Heckbert schlägt selbst vor, was man verbessern könnte: einen Abstand, der
sich nach dem Auge richtet statt nach den drei Zahlen, etwa in einem
Farbraum wie Lab, in dem gleiche Abstände gleich verschieden aussehen. Und er beschreibt
im Paper ein Verfahren, das eine fertige Palette verbessert, von Stuart Lloyd
(1957), erweitert von Robert Gray, John Kieffer und Yoseph Linde: jede Farbe
zum Mittelwert der Pixel machen, die ihr am nächsten liegen, und das so lange
wiederholen, bis sich nichts mehr ändert. Dasselbe Verfahren heißt heute
*k-means* und ist eines der ersten, das man in Kursen über maschinelles
Lernen kennenlernt.

_task(steckbrief)

## Üben und knobeln

Heckbert nennt sein Dithering Floyd-Steinberg, aber er verteilt den Fehler
anders als die Lehrbücher von heute. Wie viel macht das aus?

_task(lehrbuch)

Median Cut wählt eine gute Palette, aber nicht die beste. Heckbert beschreibt
selbst, wie man sie danach noch verbessert.

_task(verbessern)

## Wie geht es weiter?

Du hast ein Paper von der ersten Zeile bis zum letzten Pseudocode gelesen
und nachgebaut. Wenn du wissen willst, warum das Auge Grün so viel heller
sieht als Blau und wie ein Abstand aussieht, der sich nach dem Auge richtet,
steht das auf der Handbuch-Seite [Farbräume](/reference/farbraeume#cielab):
Probier dein `distance` doch einmal in Lab statt in RGB. Und wenn dir
das Dithering gefallen hat: Mit einer Palette von vier Grüntönen und
Heckberts Gewichten sieht die Straße aus wie ein Foto aus einer alten
Spielkonsole mit Kamera.
