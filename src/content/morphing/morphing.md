<div class='meta'>
image: teaser.webp
image_alt: "Drei Porträts nebeneinander vor grauem Grund: links ein Mädchen von etwa 15 Jahren mit schwarzem Pferdeschwanz und türkisem Oberteil, rechts eine Frau von etwa 80 Jahren mit grauem Dutt und lila Oberteil, in der Mitte eine Frau von etwa 50 mit grauschwarzem Haar und blauem Oberteil, die aus beiden gemischt ist."
kind: projekt
languages: [ruby, python, dart, javascript]
language: Ruby / Python / Dart / JS / GLSL
duration: 4 Doppelstunden
curriculum: "Oberstufe: Vertiefung Computergrafik (Bildverzerrung, Morphing, Shader)"
topics: [computergrafik, bildalgorithmen]
requires: [median-cut-dithering]
reference: [papers, vektoren, glsl, workspace]
</div>

<div
    class="autotoc-secondary-trigger"
    data-title="Auf dieser Seite"
    data-levels="h2,h3">
</div>

# Morphing

<p class='abstract'>
1991 verwandelte sich am Ende eines Musikvideos ein Gesicht ins nächste, so glatt, dass man kaum sagen konnte, wann das eine aufhört und das andere anfängt. Ein Jahr später beschrieben die beiden Männer hinter dem Verfahren es auf der SIGGRAPH. Du liest ihr Paper, baust ihre Linien nach, verwandelst ein Mädchen in eine alte Frau und lässt das am Ende auf dem Grafikchip hin und her laufen.
</p>

<img class='full fit-width' src='teaser.webp' alt='Drei Porträts nebeneinander vor grauem Grund: links ein Mädchen von etwa 15 Jahren mit schwarzem Pferdeschwanz und türkisem Oberteil, rechts eine Frau von etwa 80 Jahren mit grauem Dutt und lila Oberteil, in der Mitte eine Frau von etwa 50 mit grauschwarzem Haar und blauem Oberteil, die aus beiden gemischt ist.'>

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
<img class='full fit-width' src='compare.webp' alt='Zweimal dieselbe Mitte zwischen dem Mädchen und der alten Frau. Links nur überblendet: zwei Paar Augen übereinander, ein doppelter Mund, ein doppeltes Kinn, zwei Kragen. Rechts gemorpht: ein einziges Gesicht einer Frau von etwa 50 Jahren.'>

Links ist nur überblendet: Die Augen des Mädchens sitzen woanders als die der
Frau, und so sieht man beide. Rechts sind beide Bilder vorher gewarpt, so dass
Augen auf Augen, Mund auf Mund und Kinn auf Kinn liegen, und erst dann
überblendet. Das ist **Morphing**, und der Warp ist der schwierige Teil.
<!-- /after -->

## Das Paper

<div class='book'>
<i class='bi bi-file-earmark-text'></i>
<p><strong>Feature-Based Image Metamorphosis</strong>, Thaddeus Beier und Shawn Neely, Computer Graphics 26(2), SIGGRAPH ’92, 1992. Linienpaare auf den Merkmalen zweier Bilder bestimmen, wie jedes Bild gewarpt wird; dann wird überblendet. Mit Gleichungen, Pseudocode und den Fehlern, die dabei passieren: <a href='https://doi.org/10.1145/133994.134003'>frei bei der ACM</a>.</p>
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
`fade` (nur überblenden), `warp` (nur das erste Gesicht warpen) oder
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
`fade` (nur überblenden), `warp` (nur das erste Gesicht warpen) oder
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
`fade` (nur überblenden), `warp` (nur das erste Gesicht warpen) oder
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
Gesicht warpen) oder `morph`, zum Zeitpunkt t von 0 bis 1.

_include(workspace#live-server)

Öffne `index.html` so in der Vorschau. Noch meldet die Seite, dass
`interpolateLines` keine Linien zurückgibt.
<!-- /language -->

In `lines.json` stehen 57 Linienpaare: in beiden Gesichtern auf den
Augenbrauen, den Lidern, der Nase, dem Mund, dem Kinn, den Wangen, dem Haar und
dem Kragen, in derselben Reihenfolge. Ein Punkt ist `[x, y]` in Pixeln, x nach
rechts und y nach unten; eine Linie `[P, Q]`. Die Porträts sind 256 × 256 Pixel
groß und mit einem Programm erzeugt.

## Warping

### Eine Linie

Beier und Neely beschreiben einen Punkt nicht mit x und y, sondern so, wie er
zu einer Linie liegt: wie weit entlang der Linie (u) und wie weit daneben (v).

<img class='drawing d-none d-lg-block' src='linienpaar-wide.svg' alt='Links das Bild, das entsteht: eine blaue Linie von P nach Q, darüber ein oranger Punkt X. Eine grüne Strecke u läuft von P entlang der Linie bis zum Fußpunkt, eine gestrichelte grüne Strecke v steht dort senkrecht und reicht bis X. Rechts das Quellbild: eine steilere, längere Linie von P Strich nach Q Strich, und ein Punkt X Strich, der bei demselben Anteil u der Linie und demselben Abstand v in Pixeln liegt.'>
<img class='drawing d-lg-none' src='linienpaar.svg' alt='Oben das Bild, das entsteht: eine blaue Linie von P nach Q, darüber ein oranger Punkt X. Eine grüne Strecke u läuft von P entlang der Linie bis zum Fußpunkt, eine gestrichelte grüne Strecke v steht dort senkrecht und reicht bis X. Darunter das Quellbild: eine steilere, längere Linie von P Strich nach Q Strich, und ein Punkt X Strich, der bei demselben Anteil u der Linie und demselben Abstand v in Pixeln liegt.'>

u ist ein Anteil: 0 bei P, 1 bei Q. v ist ein Abstand in Pixeln, mit
Vorzeichen, je nachdem, auf welcher Seite der Punkt liegt. Mit denselben u und v
an einer anderen Linie bekommt man einen anderen Punkt, und das ist der ganze
Warp: Für jedes Pixel X des Bilds, das entsteht, sucht man den Punkt X' im
Quellbild, der zu dessen Linie so liegt wie X zur eigenen.

_task(uv)

`uv` beschreibt das Pixel X durch die Linie im Bild, das entsteht. Gleichung (3)
geht den Weg zurück: Aus u und v und der Linie im Quellbild wird der Punkt X'.

_task(quellpunkt)

### Viele Linien

Mit einer Linie lässt sich ein Bild nur drehen, verschieben und entlang der
Linie strecken. Für ein Gesicht braucht man viele: Jede Linie schlägt für jedes
Pixel ihr eigenes X' vor, und das Paper mittelt diese Vorschläge. Eine Linie
zählt umso mehr, je näher das Pixel an ihr liegt.

Was »nah« heißt, steht in einer Fußnote: Die Linien sind Strecken mit einem
Anfang P und einem Ende Q. Neben der Strecke ist der Abstand der Betrag von v,
vor P der Abstand zu P und hinter Q der Abstand zu Q.

<img class='drawing' src='strecke.svg' alt='Eine blaue Strecke von P nach Q, gestrichelte senkrechte Linien durch P und Q teilen die Ebene in drei Bereiche: u kleiner 0 links, u zwischen 0 und 1 in der Mitte, u größer 1 rechts. Links unten liegt ein Punkt X1, sein Abstand führt schräg zu P. In der Mitte liegt X2 über der Strecke, sein Abstand steht senkrecht auf ihr. Rechts unten liegt X3, sein Abstand führt schräg zu Q.'>

_task(abstand)

Aus dem Abstand macht Gleichung (4) ein Gewicht, mit drei Zahlen a, b und p,
die man einstellen kann.

_task(gewicht)

<!-- after: gewicht -->
<img class='drawing' src='gewicht.svg' alt='Ein Diagramm: nach rechts der Abstand des Pixels zur Linie von 0 bis 10 Pixeln, nach oben das Gewicht w von 0 bis 64, mit a gleich 1, b gleich 2 und p gleich 0,5. Eine blaue Kurve für eine Linie der Länge 64 beginnt bei 64, eine grüne für eine Linie der Länge 16 bei 16. Beide fallen steil ab und sind nach 4 Pixeln schon fast null.'>

So sieht deine Funktion mit den Werten der Runner aus: Auf der Linie zählt
eine Linie viel, schon wenige Pixel daneben kaum noch. Eine lange Linie zählt
mehr als eine kurze, weil p größer als 0 ist.
<!-- /after -->

Jetzt der Pseudocode für mehrere Linien. Jede Linie schlägt ihr eigenes X'
vor; das Paper rechnet mit den Verschiebungen von X zu diesen Punkten und
mittelt sie, gewichtet. Das ist dasselbe wie der gewichtete Mittelwert der
vorgeschlagenen Punkte.

<img class='drawing d-none d-lg-block' src='zwei-linien-wide.svg' alt='Links das Bild, das entsteht: zwei Linien, L1 waagerecht unten in Blau, L2 senkrecht rechts in Grün, und ein oranger Punkt X näher an L1. Rechts das Quellbild mit denselben Linien an anderen Stellen, L1 Strich schräg und L2 Strich steil. Ein blauer Kreis X1 Strich ist der Punkt, den L1 vorschlägt, ein grüner Kreis X2 Strich der von L2. Zwischen ihnen liegt der orange Punkt X Strich, viel näher an X1 Strich. Darunter: Gewichte 76 Prozent und 24 Prozent.'>
<img class='drawing d-lg-none' src='zwei-linien.svg' alt='Oben das Bild, das entsteht: zwei Linien, L1 waagerecht unten in Blau, L2 senkrecht rechts in Grün, und ein oranger Punkt X näher an L1. Darunter das Quellbild mit denselben Linien an anderen Stellen, L1 Strich schräg und L2 Strich steil. Ein blauer Kreis X1 Strich ist der Punkt, den L1 vorschlägt, ein grüner Kreis X2 Strich der von L2. Zwischen ihnen liegt der orange Punkt X Strich, viel näher an X1 Strich. Darunter: Gewichte 76 Prozent und 24 Prozent.'>

_task(viele-linien)

Mit `warpPoint` lässt sich ein Gesicht schon warpen, gemorpht ist aber noch
nichts. Vorher eine Rechnung: Wie viel Arbeit war ein einziges Bild?

_task(rechnungen)

## Der Morph

Für einen Morph fehlen noch zwei Schritte (3.4 im Paper): Linien, die vom ersten Bild
zum zweiten wandern, und das Überblenden. Zu jedem Zeitpunkt t warpt man
beide Bilder auf die Linien, die gerade dazwischen stehen, und mischt sie.

_task(linien)

<!-- after: linien -->
<img class='drawing d-none d-lg-block' src='linien-t-wide.svg' alt='Drei Quadrate nebeneinander mit den 57 Linien, die ein Gesicht nachzeichnen: Kopf, Haare, Augenbrauen, Augen, Nase, Mund, Kinn, Hals und Kragen. Links in Blau bei t gleich 0 die Linien des Mädchens, rechts in Orange bei t gleich 1 die der alten Frau mit dem Dutt oben, in der Mitte in Grün bei t gleich 0,5 die Linien dazwischen.'>
<img class='drawing d-lg-none' src='linien-t.svg' alt='Drei Quadrate untereinander mit den 57 Linien, die ein Gesicht nachzeichnen: Kopf, Haare, Augenbrauen, Augen, Nase, Mund, Kinn, Hals und Kragen. Oben in Blau bei t gleich 0 die Linien des Mädchens, unten in Orange bei t gleich 1 die der alten Frau mit dem Dutt, in der Mitte in Grün bei t gleich 0,5 die Linien dazwischen.'>

Bei t = 0,5 steht jede Linie genau in der Mitte zwischen ihren beiden Lagen.
Auf diese Linien werden beide Gesichter gewarpt.
<!-- /after -->

Ein Morph braucht neben dem Warp das Überblenden: die Farben beider
Gesichter, Pixel für Pixel gemischt.

_task(mischen)

Überblenden allein gibt doppelte Augen, wie im Bild unter »Der Fund«. Jetzt
das Gegenteil: nur warpen, ohne zu mischen.

_task(nur-warp)

<!-- after: nur-warp -->
<div class='gallery columns-3'>
<figure>
<img src='face-a.webp' alt='Das Mädchen mit schwarzem Pferdeschwanz und türkisem Oberteil, wie es ist.'>
<figcaption>Das Mädchen</figcaption>
</figure>
<figure>
<img src='warped.webp' alt='Dasselbe Mädchen, gewarpt: Kopf und Haare reichen oben höher, Augen und Ohren liegen etwas höher. Gesicht, Haut, Haare und Oberteil sind noch die des Mädchens.'>
<figcaption>gewarpt auf die Linien der Frau</figcaption>
</figure>
<figure>
<img src='face-b.webp' alt='Die alte Frau mit grauem Dutt und lila Oberteil.'>
<figcaption>Die Frau</figcaption>
</figure>
</div>

Der Warp ändert nur, wo eine Farbe sitzt, nicht welche. Erst beides
zusammen ergibt den Morph: beide Gesichter auf die Linien zum Zeitpunkt t
warpen, dann mit t mischen.
<!-- /after -->

Zum Schluss noch einmal Gleichung (4) und die Frage, was b dort tut.

_task(gewicht-b)

<!-- after: gewicht-b -->
Das Paper sagt es so: Ist b groß, folgt jedes Pixel nur der nächsten Linie;
ist b null, folgt es allen gleich. Brauchbar sei b zwischen 0,5 und 2. Die
Runner nehmen a = 1, b = 2 und p = 0,5. Probier andere Werte, indem du sie
oben im Runner änderst.
<!-- /after -->

<!-- language: ruby -->
<!-- stage: stufen/morph.rb as morph.rb -->
<!-- /language -->
<!-- language: python -->
<!-- stage: stufen/morph.py as morph.py -->
<!-- /language -->
<!-- language: dart -->
<!-- stage: stufen/morph.dart as morph.dart -->
<!-- /language -->
<!-- language: javascript -->
<!-- stage: stufen/morph.js as morph.js -->
<!-- /language -->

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

Mit diesen drei Funktionen fehlt nur noch die Schleife über alle Linien. Im
Shader rechnet sie jedes Pixel für sich, so wie der Pseudocode, nur für alle
Pixel zugleich.

_task(shader-morph)

<!-- stage: stufen/morph.frag as morph.frag -->

## Das Paper und was danach kam

### Wo das Paper schweigt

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

### Was danach kam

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
Warpen von Bildern interessiert, das Rückwärts-Rechnen für jedes Pixel
steckt auch in Texturen auf Dreiecken: in [WebGL](/webgl).
