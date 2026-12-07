<div class='meta'>
image: teaser.webp
image_alt: "Drei Körper nebeneinander auf einem hellen Boden, jeder mit weichem Schatten: links eine blaue Kugel, die in einen flachen Ring übergeht, in der Mitte eine orange, knollig verbeulte Kugel, rechts eine grüne Kugel, aus der oben rechts ein Würfel herausgeschnitten ist."
kind: projekt
languages: [ruby, python, dart, javascript]
language: Ruby / Python / Dart / JS / GLSL
duration: 4 Doppelstunden
curriculum: "Oberstufe: Vertiefung Computergrafik (Raytracing, implizite Flächen, Shader)"
topics: [computergrafik]
requires: [perlin-noise]
reference: [papers, vektoren, glsl, workspace]
</div>

<div
    class="autotoc-secondary-trigger"
    data-title="Auf dieser Seite"
    data-levels="h2,h3">
</div>

# Sphere Tracing

<p class='abstract'>
Wie zeichnet man eine Fläche, von der man nur weiß, wie weit jeder Punkt von ihr entfernt ist? 1996 zeigte John C. Hart, dass ein Strahl dann in großen, sicheren Sprüngen zur Fläche kommt. Du liest sein Paper, baust Kugel, Torus, Schnitt und Lava aus Abständen, lässt Strahlen springen, verschmilzt Körper miteinander und bringst die Szene am Ende auf den Grafikchip.
</p>

<img class='full fit-width' src='teaser.webp' alt='Drei Körper nebeneinander auf einem hellen Boden, jeder mit weichem Schatten: links eine blaue Kugel, die in einen flachen Ring übergeht, in der Mitte eine orange, knollig verbeulte Kugel, rechts eine grüne Kugel, aus der oben rechts ein Würfel herausgeschnitten ist.'>

<p class='small text-body-secondary'>Ein Blend, Lava und eine Differenz, gezeichnet mit Sphere Tracing.</p>

## Der Fund

Die drei Körper oben bestehen nicht aus Dreiecken. Jeder ist nur eine Formel,
die für jeden Punkt im Raum sagt, wie weit er vom Körper entfernt ist. Links
verschmilzt eine weitere Formel eine Kugel mit einem Ring, in der Mitte
verbeult Rauschen eine Kugel, und rechts fehlt einer Kugel ein Würfel. Ein Programm, das solche Szenen zeichnet, kommt mit wenigen
Zeilen aus, und auf Seiten wie Shadertoy laufen viele davon im Browser.

Um ein Pixel zu färben, schickt man vom Auge einen Strahl durch das Pixel in
die Szene und sucht die erste Fläche, die er trifft. Mit einer Kugel aus einer
Formel geht das mit einer quadratischen Gleichung. Mit einem verbeulten,
verschmolzenen Körper geht es nicht mehr so einfach.

_task(vorhersage)

<!-- after: vorhersage -->
Ist der nächste Punkt einer Fläche 0,8 entfernt, liegt in einer Kugel mit
dem Radius 0,8 um den Strahl herum keine Fläche: in keiner Richtung, also auch
nicht in Richtung des Strahls. Er darf genau 0,8 weiterspringen und dort neu
fragen. Vor einer Fläche werden die Sprünge immer kleiner, bis der Abstand
fast 0 ist: Der Strahl ist angekommen.
<!-- /after -->

## Das Paper

<div class='book'>
<i class='bi bi-file-earmark-text'></i>
<p><strong>Sphere Tracing: A Geometric Method for the Antialiased Ray Tracing of Implicit Surfaces</strong>, John C. Hart, The Visual Computer 12(10), 1996. Ein Strahl springt immer so weit, wie die Fläche mindestens entfernt ist, und kommt so sicher an; dazu Abstände zu Kugel, Torus, Schnitt, Blend und Rauschen: <a href='https://doi.org/10.1007/s003710050084'>bei Springer</a>, nicht frei. Harts Manuskript vom Juli 1994 hat er selbst bei <a href='https://www.researchgate.net/publication/2792108'>ResearchGate</a> hochgeladen.</p>
</div>

Hart forschte an der Washington State University, als er das Manuskript
schrieb. Die Idee hatte er schon früher benutzt: 1989 zeichnete er mit
Kollegen dreidimensionale Fraktale, mit »unbounding spheres«, Kugeln, in denen
garantiert keine Fläche liegt. Im neuen Paper wurde daraus ein Verfahren für
jede Fläche, deren Abstand man kennt oder nach unten abschätzen kann.

Lies das Paper im ersten Durchgang, wie auf der Seite
[Ein Paper lesen](/reference/papers#der-erste-durchgang-ueberfliegen). Dieses
Paper hat mehr Mathematik als die bisherigen; überspring die Beweise beim
ersten Lesen. Das Wichtigste steht in Abschnitt 2, in Figure 1 und in den
Anhängen A, D und F.

_task(ueberblick)

## Einrichten

Leg im Terminal einen Ordner an und hol die Dateien, mit denen du arbeitest:

<!-- language: ruby -->
```bash_copy
mkdir -p ~/spheres
cd ~/spheres
wget ${web_root}/sphere-tracing/tracing.rb \
     ${web_root}/sphere-tracing/run.rb
gem install chunky_png
```

`tracing.rb` beginnt mit dem, was gegeben ist: Rechnen mit Vektoren, Noise im
Raum, ein Würfel und die Szene, die du zeichnest. Darunter stehen die
Funktionen, die du schreibst. `run.rb` schickt für jedes Pixel einen Strahl in
die Szene, ruft deine Funktionen auf und speichert das Bild in `result.png`,
160 × 120 Pixel groß; dafür braucht es das Gem `chunky_png`. Zuerst sagst du,
was gezeichnet wird (`depth`, `normals`, `light`, `steps` oder `soft`), dann
die Szene (`scene`, `carved`, `blended` oder `lava`):

```bash
ruby run.rb depth scene
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, sieht man im Bild nur den Himmel.
<!-- /language -->
<!-- language: python -->
```bash_copy
mkdir -p ~/spheres
cd ~/spheres
wget ${web_root}/sphere-tracing/tracing.py \
     ${web_root}/sphere-tracing/run.py
```

`tracing.py` beginnt mit dem, was gegeben ist: Rechnen mit Vektoren, Noise im
Raum, ein Würfel und die Szene, die du zeichnest. Darunter stehen die
Funktionen, die du schreibst. `run.py` schickt für jedes Pixel einen Strahl in
die Szene, ruft deine Funktionen auf und speichert das Bild in `result.png`,
160 × 120 Pixel groß; Pillow ist im Workspace schon da. Zuerst sagst du, was
gezeichnet wird (`depth`, `normals`, `light`, `steps` oder `soft`), dann die
Szene (`scene`, `carved`, `blended` oder `lava`):

```bash
python3 run.py depth scene
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, bricht `run.py` noch ab.
<!-- /language -->
<!-- language: dart -->
```bash_copy
mkdir -p ~/spheres
cd ~/spheres
wget ${web_root}/sphere-tracing/tracing.dart \
     ${web_root}/sphere-tracing/run.dart \
     ${web_root}/sphere-tracing/pubspec.yaml
dart pub get
```

`tracing.dart` beginnt mit dem, was gegeben ist: Rechnen mit Vektoren, Noise
im Raum, ein Würfel und die Szene, die du zeichnest. Darunter stehen die
Funktionen, die du schreibst. `run.dart` schickt für jedes Pixel einen Strahl
in die Szene, ruft deine Funktionen auf und speichert das Bild in
`result.png`, 320 × 240 Pixel groß; dafür braucht es das Paket `image` aus
`pubspec.yaml`, und `dart pub get` holt es. Zuerst sagst du, was gezeichnet
wird (`depth`, `normals`, `light`, `steps` oder `soft`), dann die Szene
(`scene`, `carved`, `blended` oder `lava`):

```bash
dart run run.dart depth scene
```

Öffne `result.png` im Explorer links mit einem Klick. Bevor du die ersten
Funktionen geschrieben hast, bricht `run.dart` noch ab.
<!-- /language -->
<!-- language: javascript -->
```bash_copy
mkdir -p ~/spheres
cd ~/spheres
wget ${web_root}/sphere-tracing/tracing.js \
     ${web_root}/sphere-tracing/index.html \
     ${web_root}/sphere-tracing/viewer.js
```

`tracing.js` beginnt mit dem, was gegeben ist: Rechnen mit Vektoren, Noise im
Raum, ein Würfel und die Szene, die du zeichnest. Darunter stehen die
Funktionen, die du schreibst. `index.html` schickt für jedes Pixel einen
Strahl in die Szene und zeigt, was deine Funktionen daraus machen, 320 × 240
Pixel groß: oben wählst du, was gezeichnet wird, und die Szene.

_include(workspace#live-server)

Öffne `index.html` so in der Vorschau. Bevor du die ersten Funktionen
geschrieben hast, sieht man nur den Himmel.
<!-- /language -->

Ein Punkt und eine Richtung sind Listen `[x, y, z]`: x nach rechts, y nach
oben, z vom Auge weg in die Szene. Das Auge steht bei `[0, 1.6, -4]` und schaut
ein wenig nach unten. Die Szene ist ein Boden, eine Kugel und ein flacher
Torus, ein Ring wie ein Schwimmreifen.

## Körper aus Abständen

### Abstände

In Harts Paper ist eine Fläche eine Funktion: Für jeden Punkt \\(x\\) gibt sie
eine Zahl, außerhalb des Körpers positiv, auf seiner Fläche 0 und innen
negativ. Ist die Zahl genau der Abstand zur Fläche, nennt Hart sie eine
»signed distance function«. Ist sie höchstens so groß wie der Abstand, ist sie
eine »signed distance bound«, eine Schranke: Mit ihr darf der Strahl nicht
ganz so weit springen, wie er könnte, aber nie zu weit.

<img class='drawing' src='abstand.svg' alt='Ein Kreis, der Querschnitt einer Kugel mit dem Radius 1. Ein grüner Punkt außerhalb mit dem Abstand plus 0,9, ein schwarzer Punkt auf dem Rand mit 0, ein roter Punkt innen mit minus 0,45. Daneben: außen positiv, auf der Fläche 0, innen negativ.'>

_task(kugel)

_task(boden)

Beim Torus misst du in zwei Schritten. Von oben gesehen liegt der Ring als
Kreis mit dem Radius `big` um die y-Achse; wie weit der Punkt in x und z von
diesem Kreis entfernt ist, heißt in der Zeichnung `ring`. Im Querschnitt ist
der Torus dann ein Kreis mit dem Radius `small`, und der Abstand zu ihm ist
der Abstand vom Punkt `[ring, y]` zu seiner Mitte minus `small`.

<img class='drawing' src='torus.svg' alt='Ein Querschnitt durch einen flachen Torus: zwei blaue Kreise links und rechts einer gestrichelten y-Achse, jeder mit dem Radius small, ihre Mitten im Abstand big von der Achse. Rechts oben ein oranger Punkt p. Eine grüne waagerechte Strecke ring führt von der Mitte des rechten Kreises unter p, eine grüne senkrechte Strecke q[1] hinauf zu p. Der orange Abstand führt von p zum Rand des Kreises.'>

_task(torus)

### Mengen

Aus einfachen Körpern baut Hart zusammengesetzte, mit Minimum und Maximum
(Abschnitt 2.5). Die Vereinigung zweier Körper ist so weit weg wie der nähere
der beiden, der Schnitt höchstens so weit wie der fernere. Für die Differenz
braucht es noch das Gegenteil eines Körpers: Außen und innen tauschen, und der
Abstand wechselt das Vorzeichen.

<img class='drawing' src='mengen.svg' alt='Drei mal dieselben zwei Kreise A und B, die sich überlappen. Links ist alles blau, was in A oder B liegt: union, das Minimum. In der Mitte nur die Linse, die in beiden liegt: intersection, das Maximum. Rechts A ohne die Linse: difference, das Maximum von a und minus b.'>

_task(mengen)

_task(schnitt)

<!-- after: schnitt -->
Ein Punkt außerhalb beider Körper (Fall IV) ist vom Schnitt mindestens so weit
weg wie vom ferneren der beiden. Er kann aber weiter weg sein, denn die
nächsten Punkte von A und B liegen nicht unbedingt im Schnitt. Für Sphere
Tracing genügt das: Mit einer Schranke springt der Strahl nie zu weit.
<!-- /after -->

Mit `difference` und einem Würfel schneidest du eine Ecke aus der Kugel.
`box` ist gegeben: Sein Abstand ist der größte der drei Abstände in x, y und
z, Harts »chessboard metric« aus Anhang B.

_task(ausgeschnitten)

<!-- after: ausgeschnitten -->
<img class='full fit-width' src='carved.webp' alt='Eine Kugel auf dem Boden, aus der oben rechts ein Würfel herausgeschnitten ist: drei ebene graue Schnittflächen, die in einer Ecke im Inneren der Kugel zusammenkommen.' style='max-width: 480px'>
<!-- /after -->

## Strahlen

### Kugeln entlang des Strahls

Jetzt springt der Strahl, nach Figure 1 des Papers. Er beginnt am Auge, bei
\\(t = 0\\), und fragt an jedem Punkt die Abstandsfunktion. Um diesen Punkt
liegt eine Kugel ohne Fläche darin, Harts »unbounding sphere«; so weit springt
er. Wird der Abstand kleiner als ein winziges ε, ist er angekommen. Erreicht
t eine größte Weite D, gibt er auf: Dann trifft er nichts.

<img class='drawing' src='strahl.svg' alt='Ein Querschnitt: ein Boden, darüber eine blaue Kugel, links das Auge. Ein grüner Strahl läuft fast waagerecht zur Kugel; um jeden seiner Punkte ein gestrichelter Kreis bis zur nächsten Fläche, die Kreise werden vor der Kugel kleiner, bis er sie trifft. Ein oranger Strahl läuft etwas steiler knapp über die Kugel hinweg; seine Kreise werden über der Kugel sehr klein und danach wieder groß.'>

In den Programmen heißt ε `EPSILON` und ist 0,001, D heißt `FAR` und ist 30.

_task(strahl)

<!-- after: strahl -->
<img class='full fit-width' src='depth-scene.webp' alt='Die Szene in Grautönen: je näher, desto heller. Vorn ist der Boden fast weiß und wird nach hinten dunkler, die Kugel und der Torus sind hellgrau, der Himmel dunkelblau.' style='max-width: 480px'>

So weit ist jedes Pixel vom Auge entfernt: Je näher die Fläche, desto heller.
Schon jetzt sieht man Kugel und Torus, obwohl dein Programm sie nur als
Abstände kennt.
<!-- /after -->

Wie viel Arbeit kostet ein Pixel? Das zeigt die Zahl der Schritte, die sein
Strahl braucht. Hart nennt ein solches Bild ein »work image«.

_task(arbeit)

_task(schritte)

<!-- after: schritte -->
<img class='full fit-width' src='steps-scene.webp' alt='Die Szene in Farben nach der Zahl der Schritte: fast alles blau, wenige Schritte. Am Rand der Kugel und des Torus ein dünner grüner und roter Saum, und quer durch das Bild am Horizont ein breiter roter Streifen mit Grün darunter.' style='max-width: 480px'>

Blau sind wenige Schritte, grün etwa 50, rot 100 und mehr. Die meisten
Schritte brauchen Strahlen, die knapp an einer Fläche entlanglaufen: an den
Rändern der Körper und am Horizont, wo der Strahl fast parallel zum Boden
läuft und der Abstand zum Boden mit jedem Schritt nur wenig wächst. Hart
beschreibt beides, die Ränder bei Figure 8 und den Horizont in Abschnitt
2.6.5.
<!-- /after -->

### Licht

Für das Licht braucht jeder Punkt seine Normale, die Richtung, in die die
Fläche schaut. Hart schreibt, sein Programm nehme dafür sechs Werte der
Abstandsfunktion rund um den Punkt (Abschnitt 4.1): Dort, wo sie am
schnellsten wächst, geht es von der Fläche weg.

_task(normale)

<!-- after: normale -->
<img class='full fit-width' src='normals-scene.webp' alt='Die Szene, gefärbt nach der Normalen: der Boden überall gleich hellgrün, weil er nach oben schaut; die Kugel und der Torus in Verläufen von Rot über Grün bis Blau, je nach Richtung der Fläche.' style='max-width: 480px'>

Die drei Zahlen der Normalen sind hier die Farben Rot, Grün und Blau. Der
Boden schaut nach oben, `[0, 1, 0]`, und ist überall gleich grün.
<!-- /after -->

Mit der Normalen bekommt jeder Punkt Licht. Wie hell er ist, sagt das
Skalarprodukt von Normale und Richtung zum Licht. Ob er im Schatten liegt,
sagt ein zweiter Strahl, diesmal vom Punkt zum Licht: Trifft er unterwegs eine
Fläche, kommt kein Licht an.

_task(licht)

<!-- after: licht -->
<img class='full fit-width' src='light-scene.webp' alt='Die Szene mit Licht von links oben: eine helle Kugel und ein heller Torus auf einem beigen Boden, jeder mit einem harten dunklen Schatten nach rechts hinten, unter blauem Himmel.' style='max-width: 480px'>
<!-- /after -->

## Verschmelzen und Lava

### Verschmelzen

Ein Blend verschmilzt zwei Körper dort, wo sie sich nahe kommen, zu einer
weichen Haut. Hart nimmt dafür den superelliptischen Blend aus Anhang D.2.
Gleichung (42) macht aus jedem Abstand ein Gewicht, das auf der Fläche 1 ist
und in der Entfernung `ra` oder `rb` auf 0 fällt; Gleichung (43) verrechnet
beide. Weit weg vom anderen Körper ist der Blend genau der Abstand zum einen.

_task(verschmelzen)

<!-- after: verschmelzen -->
<img class='full fit-width' src='blended-undivided.webp' alt='Die Kugel, mit dem Torus verschmolzen: eine glatte Haut verbindet beide. Mitten in der Haut ein dunkler Fleck, wie ein Loch.' style='max-width: 480px'>

Die Kugel geht in den Torus über, aber in der Haut ist ein dunkler Fleck. Dort
ist der Blend keine Schranke mehr: An manchen Stellen gibt er einen Abstand
an, der größer ist als der wirkliche, nachgemessen bis zu 20 Prozent. Dann
springt ein Strahl durch die Fläche hindurch. Hart schreibt nur, sein Blend
gebe mindestens 70 Prozent des Abstands an, nicht, dass er nie zu viel angibt.
<!-- /after -->

Satz 1 des Papers sagt, wie man daraus wieder eine Schranke macht: Ist eine
Funktion höchstens \\(\lambda\\)-mal so steil wie ein Abstand, ist sie
geteilt durch \\(\lambda\\) eine Schranke. Wie steil kann der Blend werden?

_task(steigung)

_task(teilen)

<!-- after: teilen -->
<img class='full fit-width' src='blended.webp' alt='Dieselbe verschmolzene Kugel mit dem Torus, die Haut jetzt glatt und ohne Fleck.' style='max-width: 480px'>

Der Fleck ist weg. Der Preis: Der Strahl springt in der Nähe der Haut nur noch
etwa sieben Zehntel so weit und braucht dort mehr Schritte.
<!-- /after -->

### Lava

In Anhang F verbeult Hart Körper mit Rauschen, so wie Perlin es in seinem
Paper tut: Zum Abstand einer Kugel kommt Noise dazu. Hart nennt sein Beispiel
»Lava«. Danach ist die Funktion kein Abstand mehr; sie ändert sich schneller,
als der Abstand es könnte.

<img class='full fit-width' src='lava-undivided.webp' alt='Eine Kugel, verbeult von Rauschen, auf dem Boden. Auf ihrer Oberfläche große schwarze Löcher, durch die Strahlen hindurchgesprungen sind.' style='max-width: 480px'>

Ohne zu teilen springen die Strahlen an vielen Stellen durch die Fläche. Das
gegebene Noise ändert sich höchstens um 2,5 je Längeneinheit; so steht es in
deiner Datei, gemessen an 200.000 Stellen.

_task(lipschitz)

_task(lava)

<!-- after: lava -->
<img class='full fit-width' src='lava.webp' alt='Dieselbe verbeulte Kugel, jetzt ohne Löcher: eine helle, knollige Oberfläche mit Beulen und Mulden, darunter ihr Schatten.' style='max-width: 480px'>
<!-- /after -->
<!-- language: ruby -->
<!-- stage: stufen/tracing.rb as tracing.rb -->
<!-- /language -->
<!-- language: python -->
<!-- stage: stufen/tracing.py as tracing.py -->
<!-- /language -->
<!-- language: dart -->
<!-- stage: stufen/tracing.dart as tracing.dart -->
<!-- /language -->
<!-- language: javascript -->
<!-- stage: stufen/tracing.js as tracing.js -->
<!-- /language -->

## Auf dem Grafikchip

Hart brauchte für Figure 8 mit 256 × 256 Pixeln über zwölf Minuten, für die
»Rock«-Lava mit sechs Oktaven Noise über zwei Stunden. Jeder Strahl wird für
sich gerechnet, ohne die anderen: genau das kann ein Grafikchip, für Tausende
Pixel zugleich. Hol den Shader und die Seite, die ihn zeigt, in denselben
Ordner:

```bash_copy
cd ~/spheres
wget ${web_root}/sphere-tracing/tracing.frag ${web_root}/sphere-tracing/tracing.html
```

Öffne `tracing.html` mit »Go Live« in der Vorschau. Noch zeigt sie nur den
Himmel. In GLSL rechnet `vec3` selbst mit Vektoren; wie GLSL funktioniert,
steht unter [GLSL](/reference/glsl).

_task(shader-strahl)

Die Szene im Shader bewegt sich: Die Kugel wandert mit der Zeit in den Torus
hinein und wieder heraus. Damit das schön aussieht, fehlen noch Blend, Normale
und Licht.

_task(shader-licht)

<!-- stage: stufen/tracing.frag as tracing.frag -->

## Das Paper und was danach kam

### Wo das Paper schweigt

Figure 1 nennt ε und D, aber keine Zahlen dafür. Auch im Shader stecken
solche Entscheidungen: Der Horizont ist ein Bogen, weil jeder Strahl nach 30
Längeneinheiten aufgibt. Hart beschreibt denselben Bogen bei Figure 9 als
»an artifact of the yonder clipping sphere«.

_task(schweigt)

Und der Blend aus Anhang D.2 ist, wie du nachgerechnet hast, ohne Teilen
keine Schranke. Hart hat seine Zahl, mindestens 70 Prozent, an seiner Szene
gemessen; in einer anderen Szene stimmt sie nicht.

### Was danach kam

Sphere Tracing wurde ein Werkzeug der Demoszene, die Grafik in winzigen
Programmen baut. 2008 zeigte Íñigo Quílez in einem Vortrag, wie man ganze
Welten in einem einzigen Shader zeichnet, mit Abstandsfunktionen,
weichen Schatten und Umgebungslicht.

<div class='history' id='history-two-triangles'>
<p><strong>Rendering Worlds with Two Triangles</strong>, Íñigo Quílez, NVScene 2008. Zwei Dreiecke bedecken den ganzen Bildschirm, und ein Pixel-Shader rechnet für jedes Pixel das Bild aus. Die ganze Demo, mit Musik, Shadern und Animation, passt in 4096 Bytes. Lies die <a href='https://iquilezles.org/articles/nvscene2008/rwwtt.pdf'>Folien des Vortrags</a>.</p>
</div>

Seit Februar 2013 gibt es [Shadertoy](https://www.shadertoy.com), gebaut von
Pol Jeremias und Íñigo Quílez: eine Seite, auf der man Shader im Browser
schreibt und teilt; viele zeichnen ihre Szenen mit Abstandsfunktionen. Die
weichen Schatten, die du unter »Üben und knobeln« baust, beschreibt Quílez in
seinem Artikel über [Schatten mit Abstandsfunktionen](https://iquilezles.org/articles/rmshadows/).
Statt Harts Blend nimmt man heute meist das »smooth minimum«, das Quílez
[nach eigener Angabe](https://iquilezles.org/articles/smin/) 2011 oder 2012
erfand; das Team von Media Molecule verbesserte es für das Spiel »Dreams«.

_task(steckbrief)

## Üben und knobeln

Harts Paper verspricht weiche Schatten durch Kegel statt Strahlen
(Abschnitt 3). Quílez hat dafür später einen einfacheren Weg gefunden: Wie
knapp ein Strahl zum Licht an einer Fläche vorbeiläuft, sagt, wie weit der
Punkt im Halbschatten liegt.

_task(weich)

<!-- after: weich -->
<img class='full fit-width' src='soft-scene.webp' alt='Die Szene mit weichen Schatten: Kugel und Torus werfen Schatten, die zur Kugel hin dunkel sind und nach außen in einen hellen Halbschatten auslaufen.' style='max-width: 480px'>
<!-- /after -->

_task(eigene)

## Wie geht es weiter?

Die Szenen auf Shadertoy bauen auf denselben Bausteinen auf: Abstände,
Minimum und Maximum, Blend und Rauschen, dazu Tricks wie die Wiederholung
eines Körpers im ganzen Raum. In der Aktivität [GLSL](/glsl) fließen Tropfen
mit dem weichen Minimum ineinander, und aus Würfeln wird ein Schwamm, in dem
man umherfliegt. Quílez sammelt auf seiner Seite die
[Abstandsfunktionen](https://iquilezles.org/articles/distfunctions/) vieler
Körper. Und wer Strahlen auch spiegeln und durch Glas schicken will, baut
einen Raytracer in [Raytracing in C](/raytracing).
