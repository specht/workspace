<div class='meta'>
image: teaser.webp
image_alt: "Zwei Schwärme aus kleinen weißen und einigen gelben Dreiecken auf dunklem Grund, aus der Nähe: Von links oben und links unten fliegen sie aufeinander zu, ihre blauen Spuren laufen in der Mitte zusammen, und rechts fliegen alle als ein Schwarm, der eine Kurve nach oben zieht. Unten rechts liegt der Anfang der ersten Seite des Papers von Reynolds von 1987, mit Titel und Autor."
kind: projekt
language: JS
duration: 3 Doppelstunden
curriculum: "Oberstufe: objektorientierte Programmierung (Objekte mit Zustand, Simulation), Vertiefung Computergrafik (Animation, Schwarmverhalten)"
topics: [computergrafik, objektorientierung]
requires: [color-quantization]
reference: [papers, vektoren, workspace]
</div>

<div
    class="autotoc-secondary-trigger"
    data-title="Auf dieser Seite"
    data-levels="h2,h3">
</div>

# Ein Schwarm aus drei Regeln

<p class='abstract'>
Kein Vogel kennt den ganzen Schwarm, und keiner führt ihn. Craig Reynolds ließ 1987 jeden Vogel nur auf seine Nachbarn achten, nach drei Regeln, die er in Worten aufschrieb, ohne eine einzige Formel. Du liest sein Paper, machst aus den Worten Funktionen, lässt einen Schwarm entstehen und siehst, was passiert, wenn eine Regel fehlt.
</p>

<img class='full' src='teaser.webp' alt='Zwei Schwärme aus kleinen weißen und einigen gelben Dreiecken auf dunklem Grund, aus der Nähe: Von links oben und links unten fliegen sie aufeinander zu, ihre blauen Spuren laufen in der Mitte zusammen, und rechts fliegen alle als ein Schwarm, der eine Kurve nach oben zieht. Unten rechts liegt der Anfang der ersten Seite des Papers von Reynolds von 1987, mit Titel und Autor.'>

## Der Fund

Ein Schwarm aus Tausenden Staren dreht am Abendhimmel, zieht sich zusammen,
teilt sich und findet wieder zusammen, und nie stoßen zwei Vögel zusammen. Wer
das in einem Film zeigen will, kann nicht jedem Vogel einen Weg vorgeben.
Reynolds schreibt, das wäre mühsam, voller Fehler und kaum zu ändern. Wie
entsteht ein Schwarm also?

_task(vorhersage)

<!-- after: vorhersage -->
Die erste Antwort ist Reynolds' Idee, und er stützt sie auf die Biologie:
Jeder Vogel handle »solely on the basis of its own local perception of the
world«, nur nach dem, was er um sich herum sieht. Einen Anführer gibt es
nicht, und die Mitte des ganzen Schwarms kennt kein Vogel.
<!-- /after -->

## Das Paper

<div class='book'>
<i class='bi bi-file-earmark-text'></i>
<p><strong>Flocks, Herds, and Schools: A Distributed Behavioral Model</strong>, Craig W. Reynolds, Computer Graphics 21(4), SIGGRAPH ’87, 1987. Ein Schwarm aus Figuren, die er Boids nennt: Jede fliegt für sich, nach drei Regeln für ihre Nachbarn, und daraus entstehen Schwärme, Herden und Fischschwärme: <a href='https://doi.org/10.1145/37402.37406'>frei bei der ACM</a>.</p>
</div>

_person(reynolds)

Symbolics baute Rechner für die Programmiersprache Lisp, und auf einem davon
flogen die ersten Boids. Ein Boid ist für Reynolds eine
Schildkröte wie in der Sprache Logo, nur in drei Dimensionen: Sie hat eine Lage
und eine Richtung, fliegt vorwärts und dreht sich. Seine Boids und ihre Wege
seien »exactly equivalent« zu diesen Schildkröten. Wenn du schon mit einer
[Turtle](/turtle-1) gezeichnet hast, kennst du also Reynolds' Boids.

Lies das Paper im ersten Durchgang, wie auf der Seite
[Ein Paper lesen](/reference/papers#der-erste-durchgang-ueberfliegen). Diesmal
steht das Verfahren nicht als Formel oder Pseudocode da, sondern in Sätzen.
Das Wichtigste findest du unter »Simulated Flocks«, »Arbitrating Independent
Behaviors« und »Simulated Perception«.

_task(achtzig)

<!-- after: achtzig -->
Jeder Boid muss jeden anderen ansehen, ob er nah genug ist. Reynolds nennt das
»O(N²)«: Doppelt so viele Boids brauchen viermal so viele Vergleiche. Was er
dagegen vorschlägt, steht unter »Üben und knobeln«.
<!-- /after -->

Im zweiten Durchgang geht es um die drei Regeln. Reynolds beschreibt sie in
Sätzen, ohne eine Formel. Bevor du sie programmierst, übersetz sie selbst.

_task(regeln)

## Einrichten

Leg im Terminal einen Ordner an und hol die Dateien:

```bash_copy
mkdir -p ~/boids
cd ~/boids
wget ${web_root}/boids/boids.js \
     ${web_root}/boids/index.html \
     ${web_root}/boids/viewer.js
```

`boids.js` beginnt mit vier Funktionen für Vektoren `[x, y]`: `add`, `sub`,
`scale` und `length`. Darunter stehen die Funktionen, die du schreibst. Ein
Boid ist ein Objekt mit seiner Lage und seiner Geschwindigkeit:

```javascript
const boid = { pos: [10, 20], vel: [0.5, 0] };   // bei (10, 20), fliegt nach rechts
```

Gemessen wird in Körperlängen, wie bei Reynolds: Der Himmel in `index.html` ist
160 Körperlängen breit und 90 hoch, und 150 Boids fliegen darin.

_include(workspace#live-server)

Öffne `index.html` so in der Vorschau. Noch meldet die Seite, dass `neighbors`
keine Liste zurückgibt.

## Die Nachbarn

Alle drei Regeln handeln von den »nearby flockmates«, den Nachbarn in der
Nähe. Reynolds nimmt dafür eine Kugel um jeden Boid; du nimmst einen Kreis.

_task(nachbarn)

## Drei Regeln

Reynolds nennt die Regeln »in order of decreasing precedence«, die wichtigste
zuerst:

1. **Collision Avoidance:** nicht mit den Nachbarn zusammenstoßen.
2. **Velocity Matching:** so schnell und in dieselbe Richtung fliegen wie die
   Nachbarn.
3. **Flock Centering:** nah bei den Nachbarn bleiben.

Jede Regel ist bei ihm ein Wunsch, eine Beschleunigung: »if I were in charge,
I would accelerate in that direction«. Wie stark ein Nachbar zählt, hängt vom
Abstand ab. Zuerst nahm Reynolds den Abstand linear, und der Schwarm federte
hin und her. Mit dem Quadrat des Abstands wurde er ruhiger, und das passte zu
den Messungen, die Brian Partridge an Fischschwärmen gemacht hatte.

Für Collision Avoidance schiebt jeder Nachbar den Boid von sich weg, ein naher
stärker als ein ferner. Der Wunsch ist die Summe aller Schübe.

<img class='drawing' src='regel-abstand.svg' alt='Ein oranges Dreieck, der Boid, in der Mitte eines gestrichelten Kreises, seiner Nachbarschaft. Fünf blaue Dreiecke, seine Nachbarn, liegen ringsum verteilt, gestrichelte Linien verbinden sie mit ihm. Ein grüner Pfeil zeigt vom Boid nach links oben, weg von den Nachbarn: die Summe ihrer Schübe.'>

_task(abstand)

Velocity Matching schaut nicht auf die Lage der Nachbarn, sondern auf ihre
Geschwindigkeit. Der Wunsch ist der Unterschied zwischen dem Mittelwert ihrer
Geschwindigkeiten und der eigenen: der Pfeil, den der Boid zu seiner
Geschwindigkeit hinzufügen müsste, um so zu fliegen wie seine Nachbarn.

<img class='drawing' src='regel-gleichschritt.svg' alt='Derselbe Boid mit fünf Nachbarn. Die Nachbarn fliegen alle ungefähr nach rechts, der Boid nach unten. Ein oranger Pfeil zeigt seine Geschwindigkeit nach unten, ein blauer den Mittelwert der Geschwindigkeiten der Nachbarn nach rechts. Ein grüner Pfeil führt von der Spitze des orangen zur Spitze des blauen: der Wunsch.'>

_task(gleichschritt)

Flock Centering schaut wieder auf die Lage. Anders als Collision Avoidance zieht
es den Boid aber zu den Nachbarn hin, zu ihrer Mitte.

<img class='drawing' src='regel-mitte.svg' alt='Der Boid im Kreis seiner Nachbarschaft, die fünf Nachbarn liegen alle rechts von ihm. Gestrichelte Linien führen von ihnen zu einem grünen Kreuz, ihrer Mitte. Ein grüner Pfeil zeigt vom Boid zu diesem Kreuz.'>

_task(mitte)

## Die Wünsche verrechnen

Drei Regeln wünschen drei Richtungen. Der Boid fliegt aber nur in eine.
Reynolds kürzt zuerst jeden Wunsch auf eine größte Länge.

_task(kuerzen)

Dann müssen die Wünsche zu einer Beschleunigung werden.

_task(mittel)

<!-- after: mittel -->
Reynolds gibt ein Beispiel: Wer über einem Gitter aus Straßen zwischen
Hochhäusern fliegt, für den sind »nach Norden« und »nach Osten« beide gute
Ideen, »nach Nordosten« aber eine schlechte. Darum verteilt er eine feste
Menge Beschleunigung der Reihe nach: Die wichtigste Regel bekommt so viel, wie
sie verlangt, die nächste, was übrig ist, und wenn nichts mehr übrig ist,
gehen die übrigen leer aus.
<!-- /after -->

_task(verteilen)

## Fliegen

_task(schritt)

Wenn alles stimmt, entstehen in `index.html` nach ein paar Sekunden Schwärme,
die sich teilen und wieder vereinen. Probier, was die Regeln einzeln tun.

_task(ohne-abstand)

<!-- after: ohne-abstand -->
<div class='gallery'>
<figure>
<img src='schwarm.webp' alt='Der Himmel nach 900 Schritten mit allen drei Regeln: fünf Schwärme aus hellen Dreiecken, in jedem liegen die Boids mit kleinen Lücken nebeneinander.'>
<figcaption>Alle drei Regeln, nach 900 Schritten</figcaption>
</figure>
<figure>
<img src='ohne-abstand.webp' alt='Derselbe Himmel nach 900 Schritten ohne Collision Avoidance: nur noch zehn einzelne Dreiecke, weit verstreut. Unter jedem fliegen viele Boids genau übereinander.'>
<figcaption>Ohne Collision Avoidance: Von 150 Boids sieht man zehn.</figcaption>
</figure>
</div>

Die anderen beiden Regeln ziehen die Boids zueinander, und nichts hält sie
mehr auseinander. Schieb Collision Avoidance wieder auf 1 und probier Flock
Centering.
<!-- /after -->

_task(ganze-mitte)

<!-- after: ganze-mitte -->
<img class='full' src='ganze-mitte.webp' alt='Der Himmel nach 900 Schritten mit Flock Centering zur Mitte des ganzen Schwarms: alle 150 Boids in einer einzigen runden Gruppe rechts unten, alle in dieselbe Richtung.'>

Genau das passierte Reynolds mit einer frühen Fassung: Zieht jeder Boid zur
Mitte aller, laufen auch weit verstreute Boids alle zugleich auf einen Punkt
zu. Ein Schwarm, schreibt er, entsteht nur aus »a limited, localized view of
the world«.
<!-- /after -->

Vergleich auch »gewichteter Mittelwert« mit `combine`: Bei welchem bleiben
mehr Boids im Abstand?

## Wo das Paper schweigt

Reynolds nennt keine einzige Zahl für seine Regeln: nicht, wie groß die
Nachbarschaft ist, wie stark jede Regel zieht, wie schnell ein Boid fliegen
darf. Alle Zahlen in `index.html` sind ausprobiert. Und seine Schwärme fliegen
im Raum, gelenkt von Zielen und Hindernissen; wo ein Himmel aufhört, sagt er
nicht.

_task(rand)

## Was danach kam

Reynolds' Schwarm war langsam: Für 80 Boids brauchte ein Bild auf seiner Lisp
Machine etwa 95 Sekunden, ein Test von zehn Sekunden etwa acht Stunden. Dein
Browser rechnet 150 Boids viele Male in der Sekunde.

1992 flog sein Modell ins Kino: In »Batman Returns« entstanden die Schwärme
von Fledermäusen und die Pinguine, die durch Gotham City marschieren, mit
abgewandelten Fassungen seiner Software. Zwei Jahre später stürmte in Disneys
»Der König der Löwen« eine Herde Gnus in wilder Flucht, auch sie ein
Schwarm aus Regeln.

_task(steckbrief)

## Üben und knobeln

Bis jetzt hat jeder Boid drei Wünsche. Ein vierter kommt vor allen anderen:
weg von einem Raubvogel.

_task(flucht)

Zum Schluss die Rechenzeit: `neighbors` vergleicht noch immer jeden Boid mit
allen anderen, 22.350 Mal für jedes Bild.

_task(faecher)

## Wie geht es weiter?

Ein Boid ist ein Objekt mit Zustand, das sich nach Regeln verändert. Wer
solche Objekte als Klassen entwerfen will, findet das in
[Supermarkt](/supermarkt), wo Kundinnen und Kassen einen Samstag an den
Kassen simulieren. Und wenn dir gefällt, wie aus einfachen Regeln Verhalten entsteht:
Reynolds hat 1999 eine ganze Sammlung solcher Regeln beschrieben,
[»Steering Behaviors For Autonomous Characters«](https://www.red3d.com/cwr/steer/),
für Fliehen, Verfolgen, Ausweichen und Folgen eines Wegs.
