<div class='meta'>
image: teaser.webp
image_alt: "Ein Gletschersee in Island im Abendlicht, mit Eisschollen, verschneiten Bergen und orangefarbenen Wolken. Links am Himmel ein lila Heißluftballon, umgeben von einem Oval aus tiefblauem Himmel. Rechts derselbe Ballon ohne Rand, rosa und orange im Licht des Abendhimmels."
kind: projekt
languages: [ruby, python, dart, javascript]
language: Ruby / Python / Dart / JS
duration: 3 Doppelstunden
curriculum: "Oberstufe: Vertiefung Computergrafik (Bildbearbeitung, nahtloses Einfügen, Gradienten), Algorithmen und Datenstrukturen (lineare Gleichungssysteme, Iteration bis zur Konvergenz)"
topics: [computergrafik, bildalgorithmen]
requires: [image-quilting]
reference: [papers, workspace]
</div>

<div
    class="autotoc-secondary-trigger"
    data-title="Auf dieser Seite"
    data-levels="h2,h3">
</div>

# Poisson Image Editing

<p class='abstract'>
Wer einen Ausschnitt aus einem Foto in ein anderes setzt, sieht fast immer den Rand. 2003 zeigten Patrick Pérez, Michel Gangnet und Andrew Blake, wie der Rand verschwindet: Man übernimmt nicht die Farben des Ausschnitts, sondern nur, wie sie sich von Pixel zu Pixel ändern, und berechnet das Innere so, dass es am Rand genau zu seiner neuen Umgebung passt. Du liest ihr Paper, löst das Gleichungssystem dahinter Pixel für Pixel und setzt einen Ballon in einen Abendhimmel, Text auf eine Mauer und eine Telefonzelle in Farbe in eine graue Straße.
</p>

<img class='full fit-width' src='teaser.webp' alt='Ein Gletschersee in Island im Abendlicht, mit Eisschollen, verschneiten Bergen und orangefarbenen Wolken. Links am Himmel ein lila Heißluftballon, umgeben von einem Oval aus tiefblauem Himmel. Rechts derselbe Ballon ohne Rand, rosa und orange im Licht des Abendhimmels.'>

<p class='small text-body-secondary'>Links der Ballon hineinkopiert, rechts mit Poisson Image Editing eingefügt. Fotos: Kenny Muir, 2006, CC BY 2.0 (<a href='https://commons.wikimedia.org/wiki/File:Jokulsarlon_lake,_Iceland.jpg'>Gletschersee Jökulsárlón</a>); Tomascastelazo, 2011, CC BY-SA 3.0 (<a href='https://commons.wikimedia.org/wiki/File:Hot_air_balloon_and_moon.jpg'>Ballon</a>), jeweils zugeschnitten.</p>

## Der Fund

Beide Ballons oben stammen aus demselben Foto, aufgenommen vor einem
tiefblauen Himmel. Links ist der Ballon mit einem Oval aus seinem Himmel
hineinkopiert, und man sieht sofort, dass er nicht dazugehört. Rechts hat ein
Programm denselben Ausschnitt eingefügt: Der blaue Himmel ist verschwunden,
obwohl niemand den Ballon genau ausgeschnitten hat, und der Ballon leuchtet
im Abendlicht.

_task(vorhersage)

<!-- after: vorhersage -->
Die erste Antwort ist die Idee des Papers. Der Ballon behält seine Muster,
seine hellen und dunklen Streifen, aber welche Farbe er insgesamt hat, ergibt
sich aus dem Rand, und der liegt im Abendhimmel. Weichzeichnen lässt einen
blauen Schleier stehen, und eine feste Änderung aller Farben passt nicht zu
einem Himmel, der links anders aussieht als rechts.
<!-- /after -->

## Das Paper

<div class='book'>
<i class='bi bi-file-earmark-text'></i>
<p><strong>Poisson Image Editing</strong>, Patrick Pérez, Michel Gangnet und Andrew Blake, ACM Transactions on Graphics 22(3), SIGGRAPH 2003. Teile eines Bildes nahtlos einfügen und verändern, indem man eine Poisson-Gleichung löst: <a href='https://doi.org/10.1145/882262.882269'>bei der ACM</a>, frei zu lesen.</p>
</div>

Die drei forschten bei Microsoft Research in Cambridge, England. Ihr Paper
erschien in der Zeitschrift der ACM für Computergrafik und wurde auf der
SIGGRAPH 2003 vorgetragen. Es hat nur sechs Seiten, aber mehr Mathematik als
die Paper davor: Gradienten, eine Gleichung aus der Physik und ein großes
Gleichungssystem. Diese Seite erklärt alles, was du davon brauchst, und
bleibt dabei bei Pixeln.

_person(blake)

Lies das Paper im ersten Durchgang, wie auf der Seite
[Ein Paper lesen](/reference/papers#der-erste-durchgang-ueberfliegen): Abstract,
Introduction, die Bilder und den Schluss. Zwei Wörter kommen ständig vor. Der
**Gradient** sagt, wie sich die Werte eines Bildes von Pixel zu Pixel ändern,
nach rechts und nach unten. Der **Laplace-Operator** sagt, wie sehr ein Pixel
vom Mittelwert seiner Nachbarn abweicht: Auf einer glatten Fläche ist er 0,
an einer Kante groß.

_task(warum)

<!-- after: warum -->
Der erste Grund kommt aus der Psychologie: Langsame Änderungen der Helligkeit
über ein Bild hinweg bemerken wir kaum, Sprünge zwischen Nachbarn sehr wohl.
Der zweite aus der Mathematik: Kennt man eine Funktion am Rand eines Gebiets
und ihren Laplace-Operator innen, liegt sie fest. Man darf also den Laplace-Operator des Ballons
nehmen und den Rand des Abendhimmels, und es gibt genau ein Bild, das beides
erfüllt.
<!-- /after -->

## Einrichten

Leg im Terminal einen Ordner an und hol die Dateien, mit denen du arbeitest:

<!-- language: ruby -->
```bash_copy
mkdir -p ~/poisson
cd ~/poisson
wget ${web_root}/poisson-image-editing/poisson.rb \
     ${web_root}/poisson-image-editing/run.rb \
     ${web_root}/poisson-image-editing/lake.png \
     ${web_root}/poisson-image-editing/hot-air-balloon.png \
     ${web_root}/poisson-image-editing/balloon.png \
     ${web_root}/poisson-image-editing/phone-box.png \
     ${web_root}/poisson-image-editing/bricks.png \
     ${web_root}/poisson-image-editing/text.png \
     ${web_root}/poisson-image-editing/coffee.png
gem install chunky_png
```

`poisson.rb` beginnt mit dem, was gegeben ist, darunter stehen die
Funktionen, die du schreibst. Ein Bild ist wie bei Image Quilting ein Array
von Zeilen, jede Zeile ein Array von Farben `[r, g, b]`. Gerechnet wird aber
mit einem Farbkanal nach dem anderen: `channel` macht aus einem Bild ein
Array von Zeilen mit Kommazahlen, `combine` aus drei Kanälen wieder ein Bild.
Eine Maske sagt, welche Pixel neu berechnet werden:

<!-- page-code: own -->
```ruby
rot = channel(bild, 0)                          # die roten Werte als Kommazahlen
maske = ellipse(320, 200, 175, 121, 30, 9)      # Breite, Höhe, Mitte, Radien
maske[121][175]                                 # true: wird neu berechnet
```

`run.rb` ruft deine Funktionen mit einem der Bilder auf und speichert das
Ergebnis in `result.png`; dafür braucht es das Gem `chunky_png`. Dahinter
sagst du, welches Bild:

```bash
ruby run.rb moon
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, bricht `run.rb` noch ab.
<!-- /language -->
<!-- language: python -->
```bash_copy
mkdir -p ~/poisson
cd ~/poisson
wget ${web_root}/poisson-image-editing/poisson.py \
     ${web_root}/poisson-image-editing/run.py \
     ${web_root}/poisson-image-editing/lake.png \
     ${web_root}/poisson-image-editing/hot-air-balloon.png \
     ${web_root}/poisson-image-editing/balloon.png \
     ${web_root}/poisson-image-editing/phone-box.png \
     ${web_root}/poisson-image-editing/bricks.png \
     ${web_root}/poisson-image-editing/text.png \
     ${web_root}/poisson-image-editing/coffee.png
```

`poisson.py` beginnt mit dem, was gegeben ist, darunter stehen die
Funktionen, die du schreibst. Ein Bild ist wie bei Image Quilting eine Liste
von Zeilen, jede Zeile eine Liste von Farben `[r, g, b]`. Gerechnet wird aber
mit einem Farbkanal nach dem anderen: `channel` macht aus einem Bild eine
Liste von Zeilen mit Kommazahlen, `combine` aus drei Kanälen wieder ein Bild.
Eine Maske sagt, welche Pixel neu berechnet werden:

<!-- page-code: own -->
```python
rot = channel(bild, 0)                          # die roten Werte als Kommazahlen
maske = ellipse(320, 200, 175, 121, 30, 9)      # Breite, Höhe, Mitte, Radien
maske[121][175]                                 # True: wird neu berechnet
```

`run.py` ruft deine Funktionen mit einem der Bilder auf und speichert das
Ergebnis in `result.png`; Pillow ist im Workspace schon da. Dahinter sagst
du, welches Bild:

```bash
python3 run.py moon
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, bricht `run.py` noch ab.
<!-- /language -->
<!-- language: dart -->
```bash_copy
mkdir -p ~/poisson
cd ~/poisson
wget ${web_root}/poisson-image-editing/poisson.dart \
     ${web_root}/poisson-image-editing/run.dart \
     ${web_root}/poisson-image-editing/pubspec.yaml \
     ${web_root}/poisson-image-editing/lake.png \
     ${web_root}/poisson-image-editing/hot-air-balloon.png \
     ${web_root}/poisson-image-editing/balloon.png \
     ${web_root}/poisson-image-editing/phone-box.png \
     ${web_root}/poisson-image-editing/bricks.png \
     ${web_root}/poisson-image-editing/text.png \
     ${web_root}/poisson-image-editing/coffee.png
dart pub get
```

`poisson.dart` beginnt mit dem, was gegeben ist, darunter stehen die
Funktionen, die du schreibst. Ein Bild (`Picture`) ist wie bei Image Quilting
eine Liste von Zeilen, jede Zeile eine Liste von Farben `[r, g, b]`. Gerechnet
wird aber mit einem Farbkanal nach dem anderen: `channel` macht aus einem
Bild einen `Channel`, eine Liste von Zeilen mit Kommazahlen, `combine` aus
drei Kanälen wieder ein Bild. Eine Maske (`Mask`) sagt, welche Pixel neu
berechnet werden:

<!-- page-code: own -->
```dart
final rot = channel(bild, 0);                     // die roten Werte als Kommazahlen
final maske = ellipse(320, 200, 175, 121, 30, 9); // Breite, Höhe, Mitte, Radien
maske[121][175];                                  // true: wird neu berechnet
```

`run.dart` ruft deine Funktionen mit einem der Bilder auf und speichert das
Ergebnis in `result.png`; dafür braucht es das Paket `image` aus
`pubspec.yaml`, und `dart pub get` holt es. Dahinter sagst du, welches Bild:

```bash
dart run run.dart moon
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, bricht `run.dart` noch ab.
<!-- /language -->
<!-- language: javascript -->
```bash_copy
mkdir -p ~/poisson
cd ~/poisson
wget ${web_root}/poisson-image-editing/poisson.js \
     ${web_root}/poisson-image-editing/index.html \
     ${web_root}/poisson-image-editing/viewer.js \
     ${web_root}/poisson-image-editing/lake.png \
     ${web_root}/poisson-image-editing/hot-air-balloon.png \
     ${web_root}/poisson-image-editing/balloon.png \
     ${web_root}/poisson-image-editing/phone-box.png \
     ${web_root}/poisson-image-editing/bricks.png \
     ${web_root}/poisson-image-editing/text.png \
     ${web_root}/poisson-image-editing/coffee.png
```

`poisson.js` beginnt mit dem, was gegeben ist, darunter stehen die
Funktionen, die du schreibst. Ein Bild ist wie bei Image Quilting ein Array
von Zeilen, jede Zeile ein Array von Farben `[r, g, b]`. Gerechnet wird aber
mit einem Farbkanal nach dem anderen: `channel` macht aus einem Bild ein
Array von Zeilen mit Zahlen, `combine` aus drei Kanälen wieder ein Bild. Eine
Maske sagt, welche Pixel neu berechnet werden:

<!-- page-code: own -->
```js
const rot = channel(bild, 0);                     // die roten Werte
const maske = ellipse(320, 200, 175, 121, 30, 9); // Breite, Höhe, Mitte, Radien
maske[121][175];                                  // true: wird neu berechnet
```

`index.html` zeigt ein Bild und daneben, was deine Funktionen daraus machen;
oben wählst du, welches.

_include(workspace#live-server)

Öffne `index.html` so in der Vorschau. Bevor du die ersten Funktionen
geschrieben hast, steht unter den Bildern eine Fehlermeldung.
<!-- /language -->

Die Bilder sind klein, höchstens 320 Pixel breit, damit dein Programm
schnell genug ist. Ein Pixel liegt in Zeile `y` und Spalte `x`; `y` zählt von
oben nach unten, `x` von links nach rechts. Die Namen hinter `run` (in JS die
Auswahl oben) sind: `moon` und `floe` für das Füllen, `water`, `paste` und
`balloon` für das Einfügen, `text` und `mixed` für die Mauer, `decolor` für
die Telefonzelle, `repeat` und `tile` für die Kaffeebohnen.

## Ein Loch füllen

### Die Nachbarn

Figure 1 im Paper zeigt die Namen, die alle Gleichungen benutzen.
\\(\Omega\\) (Omega) ist der Bereich, der neu berechnet wird,
\\(\partial\Omega\\) sein Rand, \\(f^\ast \\) das Bild, in das eingefügt wird, und
\\(f\\) das, was in \\(\Omega\\) herauskommen soll. Auf Pixeln ist \\(\Omega\\) die
Maske, und der Rand sind die Pixel außerhalb, die ein Pixel von \\(\Omega\\) als
Nachbarn haben. Nachbarn sind die vier Pixel links, rechts, darüber und
darunter, \\(N\_p\\) im Paper, soweit sie im Bild liegen.

<img class='drawing' src='omega.svg' alt='Ein Raster aus zehn mal sieben Pixeln. In der Mitte ein runder Bereich aus orangefarbenen Pixeln, Omega. Um ihn herum ein Ring aus hellblauen Pixeln, der Rand. Ein Pixel p am rechten Rand von Omega ist schwarz umrandet, seine vier Nachbarn haben schwarze Punkte; einer davon liegt im blauen Rand. Darunter die Legende: Omega, die Pixel, die neu berechnet werden; der Rand, mit festen Werten; N p, die vier Nachbarn des Pixels; f Stern, das Bild, in das eingefügt wird.'>

_task(nachbarn)

### Ein Durchgang

Abschnitt 2 endet mit Gleichung (7), einer Gleichung für jedes Pixel
\\(p\\) in \\(\Omega\\):

$$\begin{aligned} |N\_p| f\_p - \sum\_{q \in N\_p \cap \Omega} f\_q &= \sum\_{q \in N\_p \cap \partial\Omega} f^\ast\_q \\\\ &\quad + \sum\_{q \in N\_p} v\_{pq} \end{aligned}$$

Links steht die Zahl der Nachbarn mal der gesuchte Wert, minus die Werte der
Nachbarn in \\(\Omega\\). Rechts stehen die Werte der Nachbarn auf dem Rand
und die Summe der Führung \\(v\_{pq}\\), die sagt, wie sich \\(f\\) von
\\(p\\) zu jedem Nachbarn \\(q\\) ändern soll.

Hält man \\(f\\) außerhalb von \\(\Omega\\) einfach auf den Werten von
\\(f^\ast \\), fallen die beiden Summen über Nachbarn zusammen. Nennt man die
Summe der Führung \\(b\_p\\) und löst nach \\(f\_p\\) auf, steht da: **Ein
Pixel ist die Summe seiner Nachbarn plus \\(b\_p\\), geteilt durch die Zahl der
Nachbarn.**

<img class='drawing' src='durchgang.svg' alt='Ein Kreuz aus fünf Feldern: in der Mitte ein orangefarbenes Feld mit Fragezeichen, das Pixel p, darüber 16, links 12, rechts 20, darunter 8. Daneben b p gleich minus 4. Darunter die Rechnung: f p gleich 12 plus 20 plus 16 plus 8 plus b p, geteilt durch die Zahl der Nachbarn, gleich 52 durch 4 gleich 13.'>

Das sind so viele Gleichungen, wie \\(\Omega\\) Pixel hat, und jede hängt von den
Nachbarn ab. Das Paper löst sie mit dem **Gauß-Seidel-Verfahren**: Man geht
die Pixel der Reihe nach durch, rechnet für jedes den neuen Wert aus und
schreibt ihn sofort hinein, so dass die nächsten Pixel schon mit ihm
rechnen. Ein Durchgang macht das Bild noch nicht fertig, aber jeder bringt
es näher an die Lösung.

Ohne Führung, mit `b` überall 0, ist jedes Pixel der Mittelwert seiner
Nachbarn. Das ist die **Membran** aus Gleichung (2), die einfachste Art, ein
Loch vom Rand her zu füllen: wie eine Seifenhaut, die in einen Drahtrahmen
gespannt ist.

_task(durchgang)

### Bis sich nichts mehr ändert

Wie viele Durchgänge es braucht, sagt das Paper nicht. Deine Datei hört auf,
sobald sich in einem Durchgang kein Pixel mehr um `LIMIT` ändert, 0,01 bei
Werten von 0 bis 255, aber spätestens nach `MAX_SWEEPS` Durchgängen, falls
etwas schiefgeht.

_task(loesen)

### Der Mond und die Eisscholle

Jetzt füllst du ein Loch in einem Foto: Im Foto des Ballons liegt eine Maske
über dem Mond. Die Pixel darunter beginnen mit den Farben des Mondes und
werden Durchgang für Durchgang zu Mittelwerten ihrer Nachbarn.

_task(fuellen)

<!-- after: fuellen -->
<div class='gallery columns-2'>
<figure>
<img src='moon-before.webp' alt='Ein lila Heißluftballon von unten vor tiefblauem Himmel, rechts oben eine Mondsichel.'>
<figcaption>Das Foto</figcaption>
</figure>
<figure>
<img src='moon-after.webp' alt='Derselbe Ballon vor tiefblauem Himmel, der Mond ist verschwunden.'>
<figcaption>Der Mond mit der Membran gefüllt</figcaption>
</figure>
</div>

Der Mond ist weg, und man findet nicht, wo er war: Der Himmel um ihn herum
ist fast überall gleich blau, und mehr als den Rand braucht die Membran
nicht.
<!-- /after -->

_task(membran)

<!-- after: membran -->
<div class='gallery columns-2'>
<figure>
<img src='floe-original.webp' alt='Ein Ausschnitt aus dem See: eine flache weiße Eisscholle auf dunklem Wasser, in dem sich Berge und rosa Wolken spiegeln.'>
<figcaption>Die Eisscholle</figcaption>
</figure>
<figure>
<img src='floe-membrane.webp' alt='Derselbe Ausschnitt: Wo die Scholle war, ist ein verschwommener grauvioletter Fleck, in dem die Spiegelungen aufhören.'>
<figcaption>Mit der Membran gefüllt</figcaption>
</figure>
</div>

Die Scholle ist weg, aber wo sie war, liegt ein verschwommener Fleck.
Die Membran kennt nur die Farben am Rand, und innen macht sie alles so glatt
wie möglich. Pérez, Gangnet und Blake nennen das Ergebnis von Gleichung (2)
»unsatisfactory, blurred«, unbefriedigend und verschwommen. Was innen
passieren soll, muss von woanders kommen: von einer Führung.
<!-- /after -->
<!-- language: ruby -->
<!-- stage: stufen/poisson-fill.rb as poisson.rb -->
<!-- /language -->
<!-- language: python -->
<!-- stage: stufen/poisson-fill.py as poisson.py -->
<!-- /language -->
<!-- language: dart -->
<!-- stage: stufen/poisson-fill.dart as poisson.dart -->
<!-- /language -->
<!-- language: javascript -->
<!-- stage: stufen/poisson-fill.js as poisson.js -->
<!-- /language -->

## Nahtlos einfügen

### Die Unterschiede der Quelle

Die Führung soll sagen, wie sich \\(f\\) von Pixel zu Pixel ändert. Beim
Einfügen kommt sie aus einem zweiten Bild, der Quelle \\(g\\), etwa dem Foto
des Ballons: \\(f\\) soll sich von \\(p\\) zu \\(q\\) so ändern wie \\(g\\).
Das ist Gleichung (9), \\(v = \nabla g\\), und auf Pixeln Gleichung (11):
\\(v\_{pq} = g\_p - g\_q\\).

Für \\(b\_p\\) braucht man die Summe davon über alle Nachbarn. Das ist der
Laplace-Operator der Quelle an diesem Pixel, nur mit umgekehrtem Vorzeichen
als in der Mathematik üblich: wie viel \\(g\_p\\) über seinen Nachbarn liegt,
zusammengezählt.

_task(laplace)

### Klonen

Jetzt hat \\(f\\) innen die Unterschiede der Quelle und am Rand die Werte des
Ziels. Bevor du es baust:

_task(farbe)

<!-- after: farbe -->
<img class='drawing' src='eindimensional.svg' alt='Zwei Diagramme mit einer Zeile von 21 Pixeln als Punkten. Oben, Membran: Außen schwarze Punkte, die langsam ansteigen, das Ziel f Stern; innen, im orange hinterlegten Bereich Omega, orangefarbene Punkte auf einer Geraden zwischen den Werten am Rand. Unten, Klonen: Blaue Punkte, die Quelle g, mit einem Buckel in der Mitte; die orangefarbenen Punkte f haben denselben Buckel, liegen aber höher und treffen am Rand die schwarzen Punkte.'>

In einer einzigen Zeile von Pixeln sieht man, was passiert. Die Membran ist
dort eine Gerade zwischen den beiden Werten am Rand. Beim Klonen hat \\(f\\)
dieselben Sprünge wie \\(g\\), ist aber als Ganzes so verschoben und gekippt,
dass es am Rand die Werte von \\(f^\ast \\) trifft. Gleichung (5) sagt genau das:
\\(f\\) ist \\(g\\) plus eine Membran, die den Unterschied zwischen Ziel und Quelle
am Rand ausgleicht. Ist der Abendhimmel am Rand röter als der blaue Himmel
des Ballons, wird auch der Ballon röter.
<!-- /after -->

_task(klonen)

<!-- after: klonen -->
<div class='gallery columns-2'>
<figure>
<img src='floe-membrane.webp' alt='Der Ausschnitt aus dem See mit dem verschwommenen Fleck, wo die Scholle war.'>
<figcaption>Mit der Membran</figcaption>
</figure>
<figure>
<img src='floe-water.webp' alt='Derselbe Ausschnitt: Wo die Scholle war, ist Wasser mit Spiegelungen, die von links nach rechts durchlaufen.'>
<figcaption>Mit Wasser von daneben geklont</figcaption>
</figure>
</div>

Bei `water` ist die Quelle der See selbst, 50 Pixel nach rechts verschoben:
Wasser, das links neben der Scholle liegt. Die Spiegelungen laufen jetzt
durch, wo vorher der Fleck war. So verstecken Pérez, Gangnet und Blake in
Figure 2 Gegenstände in Fotos, die dort nicht hingehören.

Führ jetzt `paste` aus, das den Ballon nur hineinkopiert, und dann
`balloon`.

<div class='gallery columns-2'>
<figure>
<img src='balloon-paste.webp' alt='Ein Ausschnitt des Abendhimmels mit dem lila Ballon in einem Oval aus tiefblauem Himmel.'>
<figcaption><code>paste</code>: hineinkopiert</figcaption>
</figure>
<figure>
<img src='balloon-clone.webp' alt='Derselbe Ausschnitt: Der Ballon ist rosa und orange, ohne Rand, der Himmel um ihn herum ist der Abendhimmel.'>
<figcaption><code>balloon</code>: mit <code>clone</code> eingefügt</figcaption>
</figure>
</div>
<!-- /after -->
<!-- language: ruby -->
<!-- stage: stufen/poisson-clone.rb as poisson.rb -->
<!-- /language -->
<!-- language: python -->
<!-- stage: stufen/poisson-clone.py as poisson.py -->
<!-- /language -->
<!-- language: dart -->
<!-- stage: stufen/poisson-clone.dart as poisson.dart -->
<!-- /language -->
<!-- language: javascript -->
<!-- stage: stufen/poisson-clone.js as poisson.js -->
<!-- /language -->

## Schneller rechnen

### Überrelaxation

Der Ballon braucht in Python und Ruby einige Sekunden: Gauß-Seidel braucht
fast tausend Durchgänge. In jedem Durchgang ändert sich ein Pixel nur ein
kleines Stück, weil seine Nachbarn selbst noch nicht stimmen, und Änderungen
am Rand brauchen viele Durchgänge, bis sie in der Mitte ankommen.

Das Paper rechnet mit »Gauss-Seidel iteration with successive
overrelaxation«. **Überrelaxation** heißt: Wenn ein Pixel ohnehin in eine
Richtung muss, geht es gleich ein Stück weiter, als Gauß-Seidel sagt. Statt
des neuen Werts nimmt man den alten plus das \\(\omega\\)-Fache (Omega) des
Schritts dorthin. Mit \\(\omega = 1\\) ist es Gauß-Seidel wie bisher, mit
\\(\omega\\) zwischen 1 und 2
läuft jedes Pixel ein Stück über sein Ziel hinaus.

_task(relaxation)

### Wie weit?

_task(omega)

<!-- after: omega -->
<img class='drawing' src='konvergenz.svg' alt='Ein Diagramm: nach rechts die Durchgänge von 0 bis 1.000, nach oben die größte Änderung eines Durchgangs, logarithmisch von 0,01 bis 1.000. Die blaue Kurve für Omega gleich 1 fällt erst steil, dann langsam und erreicht 0,01 nach 978 Durchgängen. Die orangefarbene Kurve für Omega gleich 1,9 fällt fast senkrecht und erreicht 0,01 nach 109 Durchgängen.'>

Für den roten Kanal des Ballons braucht Gauß-Seidel 978 Durchgänge, mit
\\(\omega = 1{,}9\\) sind es 109. Mit noch größerem \\(\omega\\) springen die Pixel zu weit und
brauchen wieder länger; ab 2 werden die Fehler mit jedem Durchgang größer
statt kleiner. Welches \\(\omega\\) am besten ist, hängt von der Größe und
Form von \\(\Omega\\) ab: Für ein kleines Ω ist 1,9 zu viel. Pérez, Gangnet und Blake schreiben,
dass ihr Programm 2003 für einen runden Bereich aus 60.000 Pixeln 0,4
Sekunden je Gleichungssystem brauchte, auf einem Pentium 4, mit
Überrelaxation oder mit einem Mehrgitterverfahren, das erst auf einem groben
Raster rechnet und dann auf immer feineren.
<!-- /after -->

## Gemischte Gradienten

### Text auf der Mauer

In `text.png` steht ein Wort auf hellem Papier. Es soll auf die Mauer, als
hätte es jemand daraufgemalt, und niemand will jeden Buchstaben
ausschneiden.

_task(text-vorhersage)

<!-- after: text-vorhersage -->
<img class='full fit-width' src='text-clone.webp' alt='Eine rote Ziegelmauer mit hellen Fugen. In der Mitte das Wort Poisson in dunklen Buchstaben auf einem verwaschenen, rotbraunen Rechteck, in dem keine Ziegel und keine Fugen zu sehen sind.' style='max-width: 480px'>

Das ist Figure 6 (b) im Paper. Im Rechteck übernimmt `clone` die
Unterschiede aus `text.png`, und außer den Buchstaben ist das Papier glatt.
Von der Mauer bleiben dort nur die Farben am Rand, verschmiert wie bei der
Membran.
<!-- /after -->

Abschnitt 3 löst das mit einer Führung, die sich nicht entscheiden muss: Für
jedes Paar von Nachbarn nimmt Gleichung (13) den Unterschied aus dem Ziel
oder aus der Quelle, je nachdem, welcher größer ist. Wo ein Buchstabe ist,
gewinnt die Quelle, wo eine Fuge ist, die Mauer.

_task(gemischt)

<!-- after: gemischt -->
<img class='full fit-width' src='text-mixed.webp' alt='Dieselbe Mauer mit dem Wort Poisson in dunklen Buchstaben direkt auf den Ziegeln. Die hellen Fugen laufen durch die Buchstaben hindurch.' style='max-width: 480px'>

Das Wort steht jetzt direkt auf den Ziegeln, und die Fugen laufen durch die
Buchstaben, wo sie stärker sind als der Rand des Buchstabens. Das Paper
benutzt dieselbe Mischung in Figure 7 für einen Regenbogen, durch den man
den Himmel sieht.
<!-- /after -->

## Auswahl bearbeiten

### Grau bis auf eins

In Abschnitt 4 kommen Quelle und Ziel aus demselben Bild. Für Figure 11 ist
das Ziel \\(f^\ast \\) das Bild in Graustufen und die Quelle \\(g\\) das Bild in
Farbe.
Innen übernimmt `clone` die Unterschiede der Farben, außen bleibt alles grau.
Wie bei den anderen Bildern genügt eine grobe Maske, hier eine Ellipse um
eine Telefonzelle.

_task(entfaerben)

<!-- after: entfaerben -->
<img class='full fit-width' src='phone-box.webp' alt='Eine Straße in Chester in Graustufen. Nur die Telefonzelle in der Mitte ist rot. Der Briefkasten, ein Schild und eine Absperrung, die im Foto auch rot sind, sind grau.' style='max-width: 448px'>

Die Telefonzelle ist rot, der Briefkasten links daneben und die rote
Absperrung sind grau, obwohl sie dieselbe Farbe haben: Es zählt die Maske,
nicht die Farbe. Ganz die Farben des Fotos sind es innen aber nicht: Der
Automat in der Telefonzelle schimmert grünlich. Warum, fragt eine Aufgabe in
»Üben und knobeln«.
<!-- /after -->

### Kacheln

Am Ende von Abschnitt 4 steht noch eine Anwendung: ein Bild, das sich ohne
Naht wiederholen lässt, wie die Kacheln aus Image Quilting. Hier bleibt das
Bild selbst die Quelle, und nur sein Rand ändert sich: Oben und unten bekommt
\\(f^\ast \\) den Mittelwert der obersten und der untersten Zeile, links und rechts
ebenso. Dann ist der obere Rand gleich dem unteren, und innen sorgt `clone`
dafür, dass das Bild ohne Sprung zu seinem neuen Rand passt.

<img class='drawing' src='kachel.svg' alt='Ein Raster aus sieben mal fünf Feldern. Die oberste und die unterste Zeile sind blau: Mittelwert von oben und unten. Die linke und die rechte Spalte sind grün: Mittelwert von links und rechts. Die vier Ecken sind orange: Mittelwert aller vier Ecken. Innen Omega. Ein dicker Rahmen um alles außer der letzten Zeile und Spalte ist die Kachel; die letzte Zeile und Spalte sind gestrichelt und fallen weg.'>

_task(kacheln)

<!-- after: kacheln -->
<div class='gallery columns-2'>
<figure>
<img src='coffee-repeat.webp' alt='Kaffeebohnen, ein Foto viermal nebeneinander, zwei mal zwei: Wo die Fotos aneinanderstoßen, laufen eine waagerechte und eine senkrechte Kante, an denen die Bohnen abgeschnitten sind.'>
<figcaption><code>repeat</code>: das Foto zwei mal zwei</figcaption>
</figure>
<figure>
<img src='coffee-tile.webp' alt='Dieselben Kaffeebohnen nach tileable, zwei mal zwei: Keine Kante in der Helligkeit, nur ein weicher Streifen, wo die Kacheln aneinanderstoßen.'>
<figcaption><code>tile</code>: mit <code>tileable</code> zwei mal zwei</figcaption>
</figure>
</div>

Der untere Rand des Fotos passt nicht zum oberen und der rechte nicht zum
linken: Zwei mal zwei nebeneinander sieht man jede Kante. Nach `tileable` springt die Helligkeit nicht mehr. Wo die
Kacheln aneinanderstoßen, bleibt aber ein weicher Streifen: Der Rand ist der
Mittelwert zweier verschiedener Zeilen von Bohnen, und darin sind die Bohnen
unscharf. Image Quilting setzt dort ganze Bohnen aneinander.
<!-- /after -->
<!-- language: ruby -->
<!-- stage: stufen/poisson.rb as poisson.rb -->
<!-- /language -->
<!-- language: python -->
<!-- stage: stufen/poisson.py as poisson.py -->
<!-- /language -->
<!-- language: dart -->
<!-- stage: stufen/poisson.dart as poisson.dart -->
<!-- /language -->
<!-- language: javascript -->
<!-- stage: stufen/poisson.js as poisson.js -->
<!-- /language -->

## Das Paper und was danach kam

### Was die Seite nur erzählt

Abschnitt 4 hat noch mehr, alles mit derselben Gleichung und einer anderen
Führung. Bei **Texture flattening** (Figure 9) bleibt von den Unterschieden
zwischen Nachbarn nur übrig, was an einer Kante liegt, die ein Kantendetektor
gefunden hat: Feine Struktur verschwindet, die Umrisse bleiben. Bei
**Local illumination changes** (Figure 10) werden große Unterschiede kleiner
und kleine größer, so dass ein zu dunkel fotografierter Gegenstand heller
wird oder ein glänzender Fleck matter. Und rechts in Figure 11 bekommt eine Blume eine
andere Farbe: Die Quelle ist das Bild mit Rot mal 1,5 und Grün und Blau mal
0,5, das Ziel das Bild selbst.

### Wo das Paper schweigt

Deine Datei hat einiges entschieden, was im Paper nicht steht:

- **Wann man aufhört:** Das Paper nennt die Verfahren, aber keine Grenze.
  Bei dir ist es eine Änderung unter `LIMIT` = 0,01.
- **Wie weit:** »successive overrelaxation« steht im Paper, ein \\(\omega\\) nicht.
- **Die Kachel:** Das Paper setzt oben und unten den Mittelwert, links und
  rechts ebenso. Die Ecken gehören zu beiden; bei dir bekommen sie den
  Mittelwert aller vier. Und weil die letzte Zeile danach gleich der ersten
  ist, lässt `tileable` sie weg, ebenso die letzte Spalte.
- **Die Farben:** Das Paper rechnet in RGB, jeden Kanal für sich, und schreibt,
  dass es in anderen Farbräumen ähnlich aussieht.

Und eine Frage beantwortet es gar nicht:

_task(schweigt)

### Was danach kam

<div class='history' id='history-healing-brush'>
<p><strong>Healing Brush</strong>, Photoshop 7, 2002. Pérez, Gangnet und Blake vergleichen ihr Verfahren mit diesem Pinsel aus Photoshop 7 und schreiben, dass sie nicht wissen, wie er funktioniert und ob er eine Poisson-Gleichung löst. Ein Jahr später beschrieb ihn Todor Georgiev, der das Werkzeug bei Adobe entwickelt hatte. Der Healing Brush löst Schritt für Schritt eine Gleichung vierter Ordnung, deren Lösung am Rand nicht nur ohne Sprung, sondern auch ohne Knick in das Bild übergeht. Poisson Editing nennt er ein ähnliches Verfahren. Lies Georgievs <a href='https://download.gimp.org/references/Photoshop_Healing_Brush_a_Tool_for_Seamless_Clonin.pdf'>Paper</a>.</p>
</div>

Seit 2015, seit der Version 3.0, hat die Bibliothek OpenCV eine Funktion
`seamlessClone` mit drei Arten: `NORMAL_CLONE` ist dein `clone`,
`MIXED_CLONE` dein gemischtes Klonen, `MONOCHROME_TRANSFER` die Übertragung
aus Figure 5. Daneben stehen `colorChange`, `illuminationChange` und
`textureFlattening`, die Anwendungen aus Abschnitt 4. Die Dokumentation von
OpenCV nennt als Quelle das Paper, das du gelesen hast.

_task(steckbrief)

## Üben und knobeln

_task(rot)

<!-- after: rot -->
<img class='full fit-width' src='balloon-red.webp' alt='Das Foto des Ballons mit grauem Himmel und grauem Mond. Der Ballon ist nicht mehr lila, sondern rot, mit gelben und orangefarbenen Streifen.' style='max-width: 448px'>
<!-- /after -->

Probier auch die andere Seite von Figure 11: Schreib eine Funktion, die die
Farbe in der Maske ändert. Die Quelle ist das Bild mit Rot mal 1,5 und Grün
und Blau mal 0,5, das Ziel das Bild selbst. Welche Farbe bekommt der
Ballon, welche die Telefonzelle?

_task(eigene)

## Wie geht es weiter?

Wenn du eine Kachel mit ganzen Bohnen und ohne weichen Streifen willst, ist
[Image Quilting](/image-quilting) das Verfahren dafür. Pérez, Gangnet und
Blake zitieren es selbst, unter den Verfahren, die Löcher aus vielen kleinen
Stücken eines Bildes füllen. Und wer wissen will, wie sich OpenCV verhält,
kann in Python `pip install opencv-python` ausprobieren und `seamlessClone`
mit dem Ballon aufrufen.
