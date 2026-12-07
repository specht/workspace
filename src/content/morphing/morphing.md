<div class='meta'>
image: teaser.webp
image_alt: "Drei Porträts nebeneinander vor grauem Grund: links ein Mädchen von etwa 15 Jahren mit schwarzem Pferdeschwanz und türkisem Oberteil, rechts eine Frau von etwa 80 Jahren mit grauem Dutt und lila Oberteil, in der Mitte eine Frau von etwa 50 mit grauschwarzem Haar und blauem Oberteil, die aus beiden gemischt ist."
kind: projekt
languages: [ruby, python, dart, javascript]
language: Ruby / Python / Dart / JS / GLSL
duration: 4 Doppelstunden
curriculum: "Oberstufe: Vertiefung Computergrafik (Bildverzerrung, Morphing, Shader)"
topics: [computergrafik, bildalgorithmen]
requires: [color-quantization]
reference: [papers, vektoren, glsl, workspace]
</div>

<div
    class="autotoc-secondary-trigger"
    data-title="Auf dieser Seite"
    data-levels="h2,h3">
</div>

# Ein Gesicht wird ein anderes

<p class='abstract'>
1991 verwandelte sich am Ende eines Musikvideos ein Gesicht ins nächste, so glatt, dass man kaum sagen konnte, wann das eine aufhört und das andere anfängt. Ein Jahr später beschrieben die beiden Männer hinter dem Verfahren es auf der SIGGRAPH. Du liest ihr Paper, baust ihre Linien nach, verwandelst ein Mädchen in eine alte Frau und lässt das am Ende auf dem Grafikchip hin und her laufen.
</p>

<img class='full' src='teaser.webp' alt='Drei Porträts nebeneinander vor grauem Grund: links ein Mädchen von etwa 15 Jahren mit schwarzem Pferdeschwanz und türkisem Oberteil, rechts eine Frau von etwa 80 Jahren mit grauem Dutt und lila Oberteil, in der Mitte eine Frau von etwa 50 mit grauschwarzem Haar und blauem Oberteil, die aus beiden gemischt ist.'>

<p class='small text-body-secondary'>Die beiden Porträts sind mit einem Programm erzeugt; die Menschen darauf gibt es nicht.</p>

## Der Fund

Das Gesicht in der Mitte oben gehört zu niemandem. Es ist aus den beiden
Fotos links und rechts gerechnet, Pixel für Pixel: Augen, Nase und Mund sitzen
dort, wo sie hingehören, das Haar ist halb schwarz, halb grau, und das
Oberteil hat eine Farbe zwischen Türkis und Lila.

<div class='history' id='history-black-or-white'>
<p><strong>Michael Jackson, »Black or White«</strong>, 1991. Am Ende des Videos tanzen Menschen verschiedener Herkunft und verwandeln sich, einer in den nächsten. Die Verwandlungen machte die Firma Pacific Data Images mit dem Verfahren von Beier und Neely, nicht zwischen Fotos, sondern zwischen gefilmten Szenen. Für jede Linie musste das in vielen Bildern beider Szenen geschehen. Schau dir die <a href='https://www.youtube.com/watch?v=F2AitTPI5U0&t=327s'>Verwandlungen im Video</a> an.</p>
</div>

Der einfachste Weg von einem Bild zum anderen ist das Überblenden: jedes
Pixel langsam von seiner Farbe im ersten Bild zu seiner Farbe im zweiten.

_task(vorhersage)

<!-- after: vorhersage -->
<img class='full' src='compare.webp' alt='Zweimal dieselbe Mitte zwischen dem Mädchen und der alten Frau. Links nur überblendet: zwei Paar Augen übereinander, ein doppelter Mund, ein doppeltes Kinn, zwei Kragen. Rechts gemorpht: ein einziges Gesicht einer Frau von etwa 50 Jahren.'>

Links ist nur überblendet: Die Augen des Mädchens sitzen woanders als die der
Frau, und so sieht man beide. Rechts sind beide Bilder vorher verbogen, so dass
Augen auf Augen, Mund auf Mund und Kinn auf Kinn liegen, und erst dann
überblendet. Das ist **Morphing**, und das Verbiegen ist der schwierige Teil.
<!-- /after -->

## Das Paper

<div class='book'>
<i class='bi bi-file-earmark-text'></i>
<p><strong>Feature-Based Image Metamorphosis</strong>, Thaddeus Beier und Shawn Neely, Computer Graphics 26(2), SIGGRAPH ’92, 1992. Linienpaare auf den Merkmalen zweier Bilder bestimmen, wie jedes Bild verbogen wird; dann wird überblendet. Mit Gleichungen, Pseudocode und den Fehlern, die dabei passieren: <a href='https://doi.org/10.1145/133994.134003'>frei bei der ACM</a>.</p>
</div>

Thaddeus Beier arbeitete bei Silicon Graphics, Shawn Neely bei Pacific Data
Images, der Firma, die das Verfahren schon zwei Jahre lang benutzte, als das
Paper erschien: zuerst zwischen Fotos, dann fast nur noch zwischen gefilmten
Szenen. Morphing gab es schon vorher; das
Paper nennt Tom Brigham am New York Institute of Technology und Industrial
Light and Magic, die es in den Filmen »Willow« und »Indiana Jones und der
letzte Kreuzzug« einsetzten.

Lies das Paper im ersten Durchgang, wie auf der Seite
[Ein Paper lesen](/reference/papers#der-erste-durchgang-ueberfliegen). Diesmal
gibt es Gleichungen und Pseudocode: Die Abschnitte 3.1 bis 3.4 baust du nach.

_task(rueckwaerts)

## Einrichten

Leg im Terminal einen Ordner an und hol die Dateien, mit denen du arbeitest:

<!-- language: ruby -->
```bash_copy
mkdir -p ~/morphing
cd ~/morphing
wget ${web_root}/morphing/morph.rb \
     ${web_root}/morphing/run.rb \
     ${web_root}/morphing/face-a.png \
     ${web_root}/morphing/face-b.png \
     ${web_root}/morphing/lines.json
gem install chunky_png
```

`morph.rb` beginnt mit dem, was gegeben ist: Rechnen mit Vektoren und
`perpendicular`. Darunter stehen die Funktionen, die du schreibst. `run.rb`
liest die beiden Gesichter und die Linien, ruft deine Funktionen auf und
speichert das Bild in `result.png`. Dafür braucht es das Gem `chunky_png`. Damit es nicht zu lange dauert, rechnet `run.rb` mit 128 × 128 Pixeln; ein Morph dauert so etwa 7 Sekunden. Ein Bild entsteht so, mit
`fade` (nur überblenden), `warp` (nur das erste Gesicht verbiegen) oder
`morph`, und dem Zeitpunkt t von 0 bis 1:

```bash
ruby run.rb morph 0.5
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, bricht `run.rb` noch ab.
<!-- /language -->
<!-- language: python -->
```bash_copy
mkdir -p ~/morphing
cd ~/morphing
wget ${web_root}/morphing/morph.py \
     ${web_root}/morphing/run.py \
     ${web_root}/morphing/face-a.png \
     ${web_root}/morphing/face-b.png \
     ${web_root}/morphing/lines.json
```

`morph.py` beginnt mit dem, was gegeben ist: Rechnen mit Vektoren und
`perpendicular`. Darunter stehen die Funktionen, die du schreibst. `run.py`
liest die beiden Gesichter und die Linien, ruft deine Funktionen auf und
speichert das Bild in `result.png`. Pillow ist im Workspace schon da. Damit es nicht zu lange dauert, rechnet `run.py` mit 128 × 128 Pixeln; ein Morph dauert so etwa 7 Sekunden. Ein Bild entsteht so, mit
`fade` (nur überblenden), `warp` (nur das erste Gesicht verbiegen) oder
`morph`, und dem Zeitpunkt t von 0 bis 1:

```bash
python3 run.py morph 0.5
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, bricht `run.py` noch ab.
<!-- /language -->
<!-- language: dart -->
```bash_copy
mkdir -p ~/morphing
cd ~/morphing
wget ${web_root}/morphing/morph.dart \
     ${web_root}/morphing/run.dart \
     ${web_root}/morphing/pubspec.yaml \
     ${web_root}/morphing/face-a.png \
     ${web_root}/morphing/face-b.png \
     ${web_root}/morphing/lines.json
dart pub get
```

`morph.dart` beginnt mit dem, was gegeben ist: Rechnen mit Vektoren und
`perpendicular`. Darunter stehen die Funktionen, die du schreibst. `run.dart`
liest die beiden Gesichter und die Linien, ruft deine Funktionen auf und
speichert das Bild in `result.png`. Dafür braucht es das Paket `image` aus `pubspec.yaml`; `dart pub get` holt es. Ein Bild entsteht so, mit
`fade` (nur überblenden), `warp` (nur das erste Gesicht verbiegen) oder
`morph`, und dem Zeitpunkt t von 0 bis 1:

```bash
dart run run.dart morph 0.5
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, bricht `run.dart` noch ab.
<!-- /language -->
<!-- language: javascript -->
```bash_copy
mkdir -p ~/morphing
cd ~/morphing
wget ${web_root}/morphing/morph.js \
     ${web_root}/morphing/index.html \
     ${web_root}/morphing/viewer.js \
     ${web_root}/morphing/face-a.png \
     ${web_root}/morphing/face-b.png \
     ${web_root}/morphing/lines.json
```

`morph.js` beginnt mit dem, was gegeben ist: Rechnen mit Vektoren und
`perpendicular`. Darunter stehen die Funktionen, die du schreibst. `index.html`
zeigt die beiden Gesichter mit ihren Linien und dazwischen, was deine
Funktionen daraus machen: `fade` (nur überblenden), `warp` (nur das erste
Gesicht verbiegen) oder `morph`, zum Zeitpunkt t von 0 bis 1.

_include(workspace#live-server)

Öffne `index.html` so in der Vorschau. Noch meldet die Seite, dass
`interpolateLines` keine Linien zurückgibt.
<!-- /language -->

In `lines.json` stehen 57 Linienpaare: in beiden Gesichtern auf den
Augenbrauen, den Lidern, der Nase, dem Mund, dem Kinn, den Wangen, dem Haar und
dem Kragen, in derselben Reihenfolge. Ein Punkt ist `[x, y]` in Pixeln, x nach
rechts und y nach unten; eine Linie `[P, Q]`. Die Porträts sind 256 × 256 Pixel
groß und mit einem Programm erzeugt.

## Eine Linie

Beier und Neely beschreiben einen Punkt nicht mit x und y, sondern so, wie er
zu einer Linie liegt: wie weit entlang der Linie (u) und wie weit daneben (v).

<img class='drawing' src='linienpaar.svg' alt='Links das Bild, das entsteht: eine blaue Linie von P nach Q, darüber ein oranger Punkt X. Eine grüne Strecke u läuft von P entlang der Linie bis zum Fußpunkt, eine gestrichelte grüne Strecke v steht dort senkrecht und reicht bis X. Rechts das Quellbild: eine steilere, längere Linie von P Strich nach Q Strich, und ein Punkt X Strich, der bei demselben Anteil u der Linie und demselben Abstand v in Pixeln liegt.'>

u ist ein Anteil: 0 bei P, 1 bei Q. v ist ein Abstand in Pixeln, mit
Vorzeichen, je nachdem, auf welcher Seite der Punkt liegt. Mit denselben u und v
an einer anderen Linie bekommt man einen anderen Punkt, und das ist das ganze
Verbiegen: Für jedes Pixel X des Bilds, das entsteht, sucht man den Punkt X' im
Quellbild, der zu dessen Linie so liegt wie X zur eigenen.

_task(uv)

_task(quellpunkt)

## Viele Linien

Mit einer Linie lässt sich ein Bild nur drehen, verschieben und entlang der
Linie strecken. Für ein Gesicht braucht man viele: Jede Linie schlägt für jedes
Pixel ihr eigenes X' vor, und das Paper mittelt diese Vorschläge. Eine Linie
zählt umso mehr, je näher das Pixel an ihr liegt.

_task(abstand)

_task(gewicht)

_task(verbiegen)

_task(rechnungen)

## Der Morph

Für einen Morph fehlen noch zwei Schritte (3.4 im Paper): Linien, die vom ersten Bild
zum zweiten wandern, und das Überblenden. Zu jedem Zeitpunkt t verbiegt man
beide Bilder auf die Linien, die gerade dazwischen stehen, und mischt sie.

_task(linien)

_task(mischen)

_task(verbogen)

_task(gewicht-b)

<!-- after: gewicht-b -->
Das Paper sagt es so: Ist b groß, folgt jedes Pixel nur der nächsten Linie;
ist b null, folgt es allen gleich. Brauchbar sei b zwischen 0,5 und 2. Die
Runner nehmen a = 1, b = 2 und p = 0,5. Probier andere Werte, indem du sie
oben im Runner änderst.
<!-- /after -->

## Auf dem Grafikchip

Für ein Videobild mit 100 Linien brauchten Beier und Neely auf einer
Workstation von Silicon Graphics etwa zwei Minuten. Jedes Pixel wird für sich
gerechnet, ohne seine Nachbarn: genau das kann ein Grafikchip, für Tausende
Pixel zugleich. Hol den Shader und die Seite, die ihn zeigt, in denselben
Ordner:

```bash_copy
cd ~/morphing
wget ${web_root}/morphing/morph.frag ${web_root}/morphing/morph.html
```

Wenn du die Gesichter und `lines.json` noch nicht hast, hol sie wie unter
»Einrichten« für JS. Öffne `morph.html` mit »Go Live« in der Vorschau. Noch
werden die Gesichter nur überblendet, hin und zurück. In GLSL rechnet `vec2`
selbst mit Vektoren; wie GLSL funktioniert, steht unter [GLSL](/reference/glsl).

_task(shader-linie)

_task(shader-morph)

## Wo das Paper schweigt

Beier und Neely beschreiben, wie man Linien setzt, aber nicht, welche: Das ist
Handarbeit. Ihr erstes Projekt mit dem Werkzeug, eine Verwandlung für das Auto
Plymouth Voyager mit neun Paaren von Fotos, kostete drei Wochen Arbeit eines
Animators, und am längsten dauerte das Feilen am Ende. Auch in deinem Morph stecken solche Entscheidungen: Warum gerade 57
Linien, und warum dort?

_task(geister)

Vor einem warnt das Paper noch: Setzt man a = 0, wird das Gewicht einer Linie
auf ihr selbst unendlich, und wo sich zwei Linien kreuzen, ist das Ergebnis
nicht festgelegt. Beier und Neely zitieren dazu »Ghostbusters«: »Don’t cross
the streams.«

## Was danach kam

Für Morphs zwischen gefilmten Szenen setzten die Animatoren bei Pacific Data
Images ihre Linien in vielen Bildern beider Szenen, eine Linie über die Nase
etwa in je zehn Bildern. Das Paper nennt das viel mehr Arbeit und den
Unterschied zu Morphs zwischen Fotos »dramatic, and worth the effort«: So
entstanden die Verwandlungen in »Black or White«.

_task(steckbrief)

## Üben und knobeln

_task(polar)

## Wie geht es weiter?

Wer eigene Gesichter morphen will, braucht eigene Linien. Ein Werkzeug dafür
ist schnell gebaut: zwei Bilder nebeneinander, Klicks für P und Q, die Linien
als `lines.json` gespeichert. Fotos von anderen Menschen gehören dabei nur in
deinen eigenen Workspace, und nur, wenn sie zustimmen. Und wenn dich das
Verbiegen von Bildern interessiert, das Rückwärts-Rechnen für jedes Pixel
steckt auch in Texturen auf Dreiecken: in [WebGL](/webgl).
