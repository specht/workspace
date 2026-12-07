<div class='meta'>
image: teaser.webp
image_alt: "Drei hohe Bilder nebeneinander, alle aus derselben Funktion gerechnet: links weißer Marmor mit zwei dunklen, geschwungenen Adern, in der Mitte weiße Wolken auf blauem Himmel, rechts eine Sonne, umgeben von orangen und roten Flammen auf Schwarz."
kind: projekt
languages: [ruby, python, dart, javascript]
language: Ruby / Python / Dart / JS / GLSL
duration: 4 Doppelstunden
curriculum: "Oberstufe: Vertiefung Computergrafik (prozedurale Texturen, Rauschen nach Perlin, Shader)"
topics: [computergrafik, bildalgorithmen]
requires: [median-cut-dithering]
reference: [papers, prozedurale-texturen, glsl, workspace]
</div>

<div
    class="autotoc-secondary-trigger"
    data-title="Auf dieser Seite"
    data-levels="h2,h3">
</div>

# Perlin Noise

<p class='abstract'>
1985 zeigte Ken Perlin Bilder einer Marmorvase, eines Sonnenuntergangs über dem Meer und einer brennenden Sonne, die kein Mensch gemalt hatte: Eine einzige Funktion, die Zufall glatt macht, steckte in allen. Du liest sein Paper im Original, baust diese Funktion nach, machst daraus Marmor, Wolken und eine Corona und bringst die Corona am Ende auf dem Grafikchip zum Lodern.
</p>

<img class='full fit-width' src='teaser.webp' alt='Drei hohe Bilder nebeneinander, alle aus derselben Funktion gerechnet: links weißer Marmor mit zwei dunklen, geschwungenen Adern, in der Mitte weiße Wolken auf blauem Himmel, rechts eine Sonne, umgeben von orangen und roten Flammen auf Schwarz.'>

## Der Fund

Marmor, Wolken und Feuer oben sind keine Fotos und nicht gemalt. Alle drei
rechnet dieselbe Funktion aus, für jedes Pixel für sich, aus seiner Lage x und
y. Mit einer Zufallszahl je Pixel sähe das Bild aus wie das Rauschen eines
alten Fernsehers. Wie wird aus Zufall etwas, das wie Stein, Himmel oder Flamme
aussieht?

_task(vorhersage)

<!-- after: vorhersage -->
Die erste Antwort ist Perlins Weg: Zufallszahlen nur auf einem groben Gitter,
dazwischen weich gemischt. Jedes Pixel braucht dafür nur die vier Ecken der
Zelle, in der es liegt, und keinen Nachbarn. Perlin schreibt, die Pixel könnten
darum »in any order, in parallel, or even on different machines« gerechnet
werden: in beliebiger Reihenfolge, gleichzeitig, sogar auf verschiedenen
Rechnern. Heute rechnet so jeder Grafikchip.
<!-- /after -->

## Das Paper

<div class='book'>
<i class='bi bi-file-earmark-text'></i>
<p><strong>An Image Synthesizer</strong>, Ken Perlin, Computer Graphics 19(3), SIGGRAPH ’85, 1985. Eine Sprache, die für jedes Pixel dasselbe Programm ausführt, und darin die Funktion Noise(), aus der Perlin Marmor, Wolken, Feuer, Wasser und Seifenblasen macht: <a href='https://doi.org/10.1145/325165.325247'>frei bei der ACM</a>.</p>
</div>

_person(perlin)

Perlin schrieb das Paper am Courant Institute der New York University. Im Dank
am Ende nennt er die Firma MAGI (Mathematical Applications Group), deren Rechner
er dafür benutzen durfte. MAGI hatte für den Film »Tron« (1982) einen großen
Teil der Computerbilder gemacht, darunter die Rennen der Lichtmotorräder.

Lies das Paper im ersten Durchgang, wie auf der Seite
[Ein Paper lesen](/reference/papers#der-erste-durchgang-ueberfliegen). Du wirst
merken: Der größte Teil handelt von Perlins Sprache, dem **Pixel Stream
Editor**, der für jedes Pixel eines Bildes dasselbe Programm ausführt, so wie
heute ein Shader auf dem Grafikchip. Was du nachbaust, steht in den Abschnitten
»Noise()«, »Marble« und »Fire« und im Anhang »Turbulence«. Such sie dir heraus.

_task(eigenschaften)

Wie Noise gerechnet wird, beschreibt Perlin in einer Liste mit zwei Schritten:
erst, was auf den Punkten des Gitters liegt, dann, was zwischen ihnen
passiert.

_task(reihenfolge)

## Einrichten

Leg im Terminal einen Ordner an und hol die Dateien, mit denen du arbeitest:

<!-- language: ruby -->
```bash_copy
mkdir -p ~/perlin
cd ~/perlin
wget ${web_root}/perlin-noise/textures.rb \
     ${web_root}/perlin-noise/run.rb
gem install chunky_png
```

`textures.rb` beginnt mit dem, was gegeben ist: den Zufallszahlen des Gitters
und `lattice`, dazu drei Listen von Farben. Darunter stehen die Funktionen, die
du schreibst. `run.rb` zeichnet eine Textur mit ihnen und speichert sie in
`result.png`, x und y von 0 bis 6, 300 × 300 Pixel. Dafür braucht es das Gem `chunky_png`, wie bei Heckbert. Ein Bild entsteht so,
mit dem Namen der Textur (`noise`, `fractal`, `turbulence`, `boring_marble`,
`marble`, `clouds` oder `corona`):

```bash
ruby run.rb noise
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, bricht `run.rb` noch ab.
<!-- /language -->
<!-- language: python -->
```bash_copy
mkdir -p ~/perlin
cd ~/perlin
wget ${web_root}/perlin-noise/textures.py \
     ${web_root}/perlin-noise/run.py
```

`textures.py` beginnt mit dem, was gegeben ist: den Zufallszahlen des Gitters
und `lattice`, dazu drei Listen von Farben. Darunter stehen die Funktionen, die
du schreibst. `run.py` zeichnet eine Textur mit ihnen und speichert sie in
`result.png`, x und y von 0 bis 6, 300 × 300 Pixel. Pillow ist im Workspace schon da. Ein Bild entsteht so,
mit dem Namen der Textur (`noise`, `fractal`, `turbulence`, `boring_marble`,
`marble`, `clouds` oder `corona`):

```bash
python3 run.py noise
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, bricht `run.py` noch ab.
<!-- /language -->
<!-- language: dart -->
```bash_copy
mkdir -p ~/perlin
cd ~/perlin
wget ${web_root}/perlin-noise/textures.dart \
     ${web_root}/perlin-noise/run.dart \
     ${web_root}/perlin-noise/pubspec.yaml
dart pub get
```

`textures.dart` beginnt mit dem, was gegeben ist: den Zufallszahlen des Gitters
und `lattice`, dazu drei Listen von Farben. Darunter stehen die Funktionen, die
du schreibst. `run.dart` zeichnet eine Textur mit ihnen und speichert sie in
`result.png`, x und y von 0 bis 6, 400 × 400 Pixel. Dafür braucht es das Paket `image` aus `pubspec.yaml`; `dart pub get` holt es. Ein Bild entsteht so,
mit dem Namen der Textur (`noise`, `fractal`, `turbulence`, `boringMarble`,
`marble`, `clouds` oder `corona`):

```bash
dart run run.dart noise
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, bricht `run.dart` noch ab.
<!-- /language -->
<!-- language: javascript -->
```bash_copy
mkdir -p ~/perlin
cd ~/perlin
wget ${web_root}/perlin-noise/textures.js \
     ${web_root}/perlin-noise/index.html \
     ${web_root}/perlin-noise/viewer.js
```

`textures.js` beginnt mit dem, was gegeben ist: den Zufallszahlen des Gitters
und `lattice`, dazu drei Listen von Farben. Darunter stehen die Funktionen, die
du schreibst. `index.html` zeichnet eine Textur mit ihnen, x und y von 0 bis 6,
400 × 400 Pixel; welche, wählst du dort.

_include(workspace#live-server)

Öffne `index.html` so in der Vorschau. Die Seite meldet noch, dass `noise`
keine Farbe gibt; das ändert sich bald.
<!-- /language -->

Perlins Noise hat drei Dimensionen, x, y und z. Für ein Bild genügen zwei; was
Perlin mit der dritten macht, kommt unter »Wo das Paper schweigt«.

## Noise

### Die Gleichung eines Gitterpunkts

Perlin legt auf jeden Punkt des Gitters, dessen x und y ganze Zahlen sind, eine
lineare Gleichung: einen Gradienten, der sagt, in welche Richtung sie steigt,
und einen Wert am Gitterpunkt. Die Zahlen dafür kommen aus einer
Hashfunktion, die Perlin H nennt; welche, sagt er nicht. Bei dir gibt sie
`lattice(ix, iy)`, aus einer Tabelle, die in jeder Sprache dieselbe ist.

Zwischen den Gitterpunkten mischt Perlin die Gleichungen mit einer glatten
Kurve, »eg. cubic polynomial«. Auch welche, sagt er nicht. Fang einfacher an:
Misch geradlinig und schau, was dabei herauskommt.

_task(geradlinig)

_task(lerp)

Bleiben die Gleichungen an den Ecken. Jede Zelle des Gitters hat vier Ecken,
und jede Ecke hat ihre eigene Gleichung.

<img class='drawing' src='gitter.svg' alt='Ein Quadrat, eine Zelle des Gitters. An jeder der vier Ecken, beschriftet mit i x, i y und ihren Nachbarn, ein blauer Pfeil in eine andere Richtung: der Gradient. Im Inneren ein oranger Punkt x, y; grün sind sein Abstand zur Ecke unten links eingezeichnet, x minus i x nach rechts und y minus i y nach oben.'>

_task(corner)

### Die vier Ecken mischen

_task(gitterpunkt)

<!-- after: gitterpunkt -->
Perlin schreibt es genau so: Auf dem Gitter ist Noise der Wert `d` der
Gleichung. Dort ist der Abstand zum Gitterpunkt 0, der Gradient trägt nichts
bei, und `fade` gibt an dieser Ecke das volle Gewicht.
<!-- /after -->

_task(noise)

_task(kariert)

<!-- after: kariert -->
<img class='full fit-width' src='noise-linear.webp' alt='Ein graues Bild aus hellen und dunklen Flecken. Durch das Bild laufen gerade waagerechte und senkrechte Kanten im Abstand einer Zelle: Man sieht das Gitter als Muster aus Quadraten.' style='max-width: 400px'>

Geradlinig gemischt ist Noise an jeder Gitterlinie geknickt: Die Steigung
springt dort von einem Wert auf einen anderen, und das Auge sieht jeden Knick
als Kante. Dafür braucht Perlin die glatte Kurve.
<!-- /after -->

<!-- language: ruby -->
<!-- stage: stufen/textures-linear.rb as textures.rb -->
<!-- /language -->
<!-- language: python -->
<!-- stage: stufen/textures-linear.py as textures.py -->
<!-- /language -->
<!-- language: dart -->
<!-- stage: stufen/textures-linear.dart as textures.dart -->
<!-- /language -->
<!-- language: javascript -->
<!-- stage: stufen/textures-linear.js as textures.js -->
<!-- /language -->

### Die glatte Kurve

Die Kurve gibt das Gewicht beim Mischen: bei 0 ganz die eine Gleichung, bei 1
ganz die andere. Damit kein Knick entsteht, muss sie bei \\(t = 0\\) den Wert 0
haben und bei \\(t = 1\\) den Wert 1, und an beiden Enden muss sie waagerecht
sein. Dann schließt jede Zelle ohne Knick an die nächste an.

<img class='drawing' src='bedingungen.svg' alt='Ein Koordinatensystem mit t von 0 bis 1 nach rechts und den Werten 0 bis 1 nach oben. Unten links ein Punkt bei 0 mit einem kurzen waagerechten orangen Strich, beschriftet: Wert 0, waagerecht. Oben rechts ein Punkt bei 1, ebenso: Wert 1, waagerecht. Dazwischen ein Fragezeichen, keine Kurve.'>

Ein Polynom dritten Grades hat vier Zahlen, die man wählen kann, und die
Kurve hat vier Bedingungen. Das passt: Jede Bedingung wird eine Gleichung.

_task(gleichungssystem)

_task(fade)

<!-- after: fade -->
<img class='drawing' src='fade.svg' alt='Zwei Kurven von 0 bis 1: gestrichelt eine gerade Linie, blau die Kurve 3t² minus 2t³, die bei 0 und bei 1 waagerecht anfängt und endet, in der Mitte steiler als die Gerade.'>

Deine Kurve ist \\(3t^2 - 2t^3\\): an den Enden flach, in der Mitte steiler als
die Gerade.

<div class='gallery'>
<figure>
<img src='noise-linear.webp' alt='Noise, geradlinig gemischt: helle und dunkle Flecken mit geraden Kanten entlang der Gitterlinien.'>
<figcaption>geradlinig gemischt</figcaption>
</figure>
<figure>
<img src='noise.webp' alt='Dasselbe Noise mit der glatten Kurve: weiche helle und dunkle Flecken, alle ungefähr gleich groß, ohne Kanten.'>
<figcaption>mit der glatten Kurve</figcaption>
</figure>
</div>

Die Kanten sind weg: weiche Flecken, ungefähr so groß wie eine Zelle des
Gitters. Perlin rechnet dabei anders als du, mit den Koeffizienten der
Gleichungen statt mit ihren Werten.
<!-- /after -->

_task(gleich)

## Oktaven und Turbulenz

Noise allein hat Flecken in einer einzigen Größe, wie Perlins »Spotted Donut«.
Natur hat Einzelheiten in vielen Größen: große Wolkenfelder, darin kleinere
Wolken, darin Fransen. Perlin zählt darum Noise in vielen Größen zusammen,
jede doppelt so fein wie die vorige und halb so stark. Diese Summe nennt er ein
»1/f«-Signal.

_task(fractal)

<img class='full fit-width' src='fractal.webp' alt='Ein graues Bild wie Wolken: große helle und dunkle Bereiche, darin kleinere Flecken und feine Fransen.' style='max-width: 400px'>

Mit sechs Oktaven hat das Bild Einzelheiten in vielen Größen, wie Wolken. Im
Anhang macht Perlin daraus die **Turbulenz**, mit einem kleinen
Unterschied, der viel ausmacht.

_task(turbulence)

Zeichne die Turbulenz und leg sie neben das Bild der Oktaven oben.

_task(knicke)

<!-- after: knicke -->
Das macht der Betrag. Perlin erklärt es im Anhang: Wo Noise das Vorzeichen
wechselt, knickt der Betrag ab, und weil das in jeder Oktave passiert, gibt
es Kanten in allen Größen. Das Auge sieht darin eine Strömung mit Brüchen,
eben Turbulenz.

<img class='drawing' src='betrag.svg' alt='Oben eine Strecke Noise entlang einer Linie, eine weiche Kurve, die mehrmals durch 0 geht. Darunter ihr Betrag: dieselbe Kurve, die Teile unter 0 nach oben geklappt; an jeder Stelle, wo Noise durch 0 ging, hat sie eine scharfe Spitze nach unten, orange markiert.'>
<!-- /after -->

## Marmor, Wolken und Feuer

### Eine Farbe aus einer Zahl

Noise und Turbulenz geben Zahlen. Zu Farben macht Perlin sie mit einer
Farbkurve: Jede Zahl bekommt eine Farbe, und zwischen den Farben wird
gemischt.

_task(spline)

### Marmor

Marmor, schreibt Perlin, besteht aus Schichten, die turbulente Kräfte verformt
haben, bevor sie fest wurden. Die Schichten allein sind ein Sinus quer über das
Bild, sein `boring_marble`. Gewarpt werden sie, wenn man die Turbulenz zu x
dazuzählt.

_task(langweilig)

<img class='full fit-width' src='boring-marble.webp' alt='Gerade senkrechte Streifen: breite helle, cremeweiße Bänder und dazwischen schmale dunkle Linien.' style='max-width: 400px'>

Ein Sinus quer über das Bild gibt gerade Streifen, wo Marmor Adern hat. Die
Turbulenz verschiebt jeden Punkt ein Stück nach links oder rechts, bevor der
Sinus ihn färbt, und so werden die Streifen gewarpt.

_task(marmor)

### Wolken und Corona

Die Seifenblasen auf zwei Bildern im Paper schweben vor Wolken. Carl Ludwig
hat sie mit Perlins Sprache gemacht, und die Wolken sind eine Farbkurve über
der Turbulenz: wenig Turbulenz ist Himmel, viel ist Wolke.

_task(wolken)

Die Corona einer Sonne ist innen am heißesten und wird nach außen kühler. Jeder
Abstand von der Mitte hat darum eine Farbe. Glatt wäre das ein Kreis mit
weichem Rand; Perlin zählt die Turbulenz zum Abstand, und die Corona lodert.

_task(corona)

<!-- language: ruby -->
<!-- stage: stufen/textures.rb as textures.rb -->
<!-- /language -->
<!-- language: python -->
<!-- stage: stufen/textures.py as textures.py -->
<!-- /language -->
<!-- language: dart -->
<!-- stage: stufen/textures.dart as textures.dart -->
<!-- /language -->
<!-- language: javascript -->
<!-- stage: stufen/textures.js as textures.js -->
<!-- /language -->

## Auf dem Grafikchip

Perlin lässt seine Corona sogar wandern: In `moving_corona` verschiebt er den
Punkt, an dem er die Turbulenz ausrechnet, mit der Zeit nach außen,
`turbulence(v - frame * direction(v))`. Für seine Flammen brauchte ein Bild
eines Films auf seinem Rechner, einem Minicomputer von Gould, etwa zehn
Minuten. Ein Grafikchip rechnet heute viele solcher Bilder in der Sekunde, wenn
du die Funktionen in GLSL schreibst. Hol den Shader und eine Seite, die ihn zeigt,
in denselben Ordner:

```bash_copy
cd ~/perlin
wget ${web_root}/perlin-noise/noise.frag ${web_root}/perlin-noise/shader.html
```

Öffne `shader.html` mit »Go Live« in der Vorschau. Noch leuchtet dort nur eine
glatte Scheibe, Perlins `smooth_corona`. Jedes Mal, wenn du `noise.frag`
speicherst, lädt die Vorschau neu; einen Fehler zeigt sie unten mit der Zeile.
Wie GLSL funktioniert, steht im Handbuch unter [GLSL](/reference/glsl); in
GLSL schreibt man jede Kommazahl mit Punkt, auch `3.0` statt `3`.

In `noise.frag` gibt `lattice` die Zufallszahlen nicht aus einer Tabelle,
sondern aus einer Formel mit `sin` und `fract`: Auf dem Grafikchip ist das
einfacher. Die Corona sieht darum anders aus als in deinem Programm, aber sie
entsteht genauso.

_task(shader-noise)

Noise allein ändert das Bild noch nicht: `mainImage` benutzt es nicht. Erst
die Turbulenz, an einer Stelle, die mit der Zeit wandert, bringt die Corona zum
Lodern.

_task(shader-corona)

<!-- stage: stufen/noise.frag as noise.frag -->

## Das Paper und was danach kam

### Wo das Paper schweigt

Perlin beschreibt seine Funktion auf einer halben Seite, und vieles musstest du
selbst entscheiden: welche Hashfunktion die Zufallszahlen gibt, welches Polynom
die Kurve ist, wie lang die Gradienten sind, wie groß die Werte werden. Er
schreibt selbst, er habe »a number of surprisingly different
implementations« entwickelt und beschreibe nur die einfachste.

Eines ließ deine Fassung weg: die dritte Dimension.

_task(drei-d)

### Was danach kam

1997 bekam Perlin von der Academy of Motion Picture Arts and Sciences einen
Preis für technische Leistungen, für »Perlin Noise, a technique used to
produce natural appearing textures on computer generated surfaces for motion
picture visual effects«.

2002 verbesserte er seine Funktion selbst, an genau den Stellen, die das
Paper von 1985 offen lässt. Die Kurve \\(3t^2 - 2t^3\\) ist an den Enden
zwar waagerecht, aber gekrümmt; beim Beleuchten von Flächen aus Noise sieht man
das. Er nahm darum \\(6t^5 - 15t^4 + 10t^3\\). Und statt zufälliger Gradienten,
die sich manchmal zu sehr ähneln und Flecken geben, nahm er zwölf feste
Richtungen.

<div class='book'>
<i class='bi bi-file-earmark-text'></i>
<p><strong>Improving Noise</strong>, Ken Perlin, ACM Transactions on Graphics 21(3), SIGGRAPH 2002. Auf zwei Seiten die beiden Fehler der Fassung von 1985, die Krümmung der Kurve und die Gradienten, und wie man sie behebt: <a href='https://doi.org/10.1145/566654.566636'>bei der ACM</a>.</p>
</div>

Wie man Noise heute auf dem Grafikchip für Holz, Steine und Fliesen einsetzt,
steht auf der Handbuch-Seite
[Prozedurale Texturen](/reference/prozedurale-texturen).

_task(steckbrief)

## Üben und knobeln

Unter »Was danach kam« steht, wie Perlin seine Kurve 2002 selbst verbessert
hat. Probier sie aus.

_task(glatter)

Holz zählt Perlin in der Zusammenfassung auf, ohne Rezept.

_task(holz)

## Wie geht es weiter?

Dein Noise rechnet für jedes Pixel für sich, und genau dafür ist ein
Grafikchip gebaut. Wie man mit Shadern ganze Welten aus Formeln baut, durch
die man fliegt, zeigt die Aktivität [GLSL](/glsl). Und wenn dir die Corona
gefallen hat: Mit einer dritten Dimension für die Zeit statt der Verschiebung
lodert sie, ohne zu wandern.
