Das sechste Paper des Journal Clubs: Lernende lesen »Image Quilting for Texture Synthesis and Transfer« von Alexei Efros und William Freeman (SIGGRAPH 2001) im englischen Original und bauen Abschnitt 2 nach. In Ruby, Python, Dart oder JS: ein Block aus dem Foto, zufällig gelegt (Figure 2 a), der Fehler im überlappenden Streifen links und oben, die Wahl unter allen Blöcken bis zum 1,1-Fachen des besten Fehlers, der Quilt mit ganzen Blöcken (Figure 2 b), Gleichung (1) als dynamische Programmierung mit dem Rückweg, und der Quilt entlang des billigsten Schnitts (Figure 2 c). Am Ende steht etwas, das nicht im Paper steht: eine nahtlose Kachel, bei der der Quilt um den Rand herum weitergeht, als Hintergrund einer Website. Abschnitt 3, die Übertragung einer Textur auf ein Bild, erzählt die Seite nur.

<table class='table'>
<tr><th>Ziele</th><td>Die Lernenden können danach<ul>
<li>erklären, warum Blöcke aus einem Foto, die im überlappenden Streifen zu ihren Nachbarn passen, eine glaubwürdige größere Textur ergeben,</li>
<li>einen billigsten Weg durch eine Tabelle mit dynamischer Programmierung bestimmen und zurückverfolgen,</li>
<li>begründen, wie groß ein Block für eine Textur sein muss und was eine Toleranz bei der Auswahl bewirkt,</li>
<li>ein Verfahren so erweitern, dass seine Ränder zueinander passen, mit Indizes modulo Breite und Höhe.</li>
</ul></td></tr>
<tr><th>Voraussetzungen</th><td>Das erste Paper, <a href='/median-cut-dithering'>Median Cut und Dithering</a>: ein Bild als Liste von Farben, ein Paper lesen. Zweifach verschachtelte Schleifen und Listen von Listen. Dynamische Programmierung erklärt die Seite selbst, an einem Beispiel mit Zahlen.</td></tr>
<tr><th>Sprache</th><td>Ruby oder Python stellst du auf der <a href='/klasse'>Klassenseite</a> ein, auch Dart oder JS an die erste Stelle. Eine Aufgabe, in einer Sprache gelöst, gilt in jeder.</td></tr>
<tr><th>Ablauf</th><td><ul>
<li><b>1. Doppelstunde:</b> der Fund, mehr Mauer, warum Blöcke statt Pixel, Einrichten, <code>block</code> und der zufällige Quilt, <code>difference</code>, der Fehler links und oben.</li>
<li><b>2. Doppelstunde:</b> <code>choose</code>, der Quilt mit ganzen Blöcken, wo man schneidet, Gleichung (1), der Rückweg, der Quilt entlang des Schnitts.</li>
<li><b>3. Doppelstunde:</b> kleine Blöcke, zwei mal zwei, über den Rand, nahtlos, die Toleranz, Steckbrief; für Schnelle ein eigener Hintergrund aus einem Foto.</li>
</ul></td></tr>
<tr><th>Dateien</th><td>Alles in <code>/workspace/quilt</code>: <code>quilting.rb</code>, <code>.py</code>, <code>.dart</code> oder <code>.js</code> (oben gegeben: ein Zufall, der in allen Sprachen dieselben Zahlen liefert, <code>blank</code>, <code>paste</code>, <code>positions</code>, <code>TOLERANCE = 0.1</code>, <code>STRIDE = 2</code>) und drei Fotos, 120 Pixel breit: <code>bricks.png</code>, <code>pebbles.png</code>, <code>coffee.png</code>. In Ruby, Python und Dart dazu <code>run.rb</code>, <code>run.py</code> oder <code>run.dart</code>, das <code>result.png</code> schreibt und bei <code>quilt</code> und <code>seamless</code> <code>tiles.png</code>, das Ergebnis zwei mal zwei (Ruby braucht <code>gem install chunky_png</code>, Dart <code>dart pub get</code>); in JS <code>index.html</code> und <code>viewer.js</code> mit »Go Live«.</td></tr>
<tr><th>Prüfung</th><td><ul>
<li>Elf Aufgaben rufen Funktionen aus <code>quilt/quilting.*</code> im Workspace auf, mit einem kleinen Bild aus einer Formel (10 Zeilen, 12 Spalten) und festen Zahlen für den Zufall. Weil der Zufall in allen Sprachen derselbe ist, vergleichen die Prüfungen von <code>quilt</code> und <code>quilt_seamless</code> ganze Zeilen von Pixeln.</li>
<li>Die Aufgabe »Der Quilt« prüft nur, was mit ganzen Blöcken und mit dem Schnitt gleich ist (die Größe und die oberste Reihe der Blöcke außerhalb der Streifen); erst »Entlang des Schnitts« verlangt den Schnitt. So bleibt die frühere Aufgabe gelöst, wenn <code>quilt</code> später <code>paste_cut</code> benutzt.</li>
<li>Der »Streifen links« prüft nur Blöcke in der obersten Zeile; »Auch oben« prüft die Ecke, die nur einmal zählt. Bei <code>cut</code> gilt bei Gleichstand der kleinere Index; so steht es in der Aufgabe.</li>
<li>Zwei Fragen zum Text, vier Vorhersagen, drei Reflexionen, eine davon für Schnelle.</li>
</ul></td></tr>
</table>

#### Was das Paper sagt und was die Seite daraus macht

- **Die Kandidaten:** Im Paper kommt jeder Block des Fotos infrage. Die Dateien nehmen nur jede zweite Stelle (<code>STRIDE = 2</code>), damit ein Quilt der Mauer in Python und Ruby sechs bis sieben Sekunden dauert; mit jeder Stelle wären es viermal so viele Kandidaten.
- **Die Ecke:** Das Paper sagt nur, die beiden Wege »treffen sich in der Mitte«. Die Seite legt fest: Ein Pixel kommt aus dem neuen Block, wenn es rechts vom senkrechten und unter dem waagerechten Schnitt liegt.
- **Der Streifen:** ein Sechstel des Blocks wie im Paper, mindestens 2 Pixel; bei den Kaffeebohnen mit Blöcken von 16 Pixeln sind es 2.
- **Die Toleranz:** 0,1 wie im Paper. Mit 0 ist nur der erste Block zufällig, danach hat jeder Block genau einen besten Kandidaten (nachgezählt); mit 1 passen die Fugen der Mauer sichtbar nicht mehr. Das fragt die Reflexion »Die Toleranz«.
- **Nahtlos:** nicht im Paper. Das Bild ist <code>columns · (size − overlap)</code> breit, die letzte Spalte und die letzte Zeile ragen über den Rand und werden mit <code>% width</code> und <code>% height</code> auf die erste gelegt, mit einem Schnitt auch auf ihrer rechten und unteren Seite.
- **Texturübertragung (Abschnitt 3):** nur erzählt. Porträts aus Kaffee und Reis wurden für diese Seite ausprobiert und sahen nicht überzeugend aus.

#### Die Bilder

- Der zufällige Quilt zeigt das Raster der Blöcke und springende Fugen; der Quilt mit ganzen Blöcken Kiesel, die an geraden Kanten abgeschnitten sind; mit dem Schnitt sind die Kanten weg.
- Mit Blöcken von 8 Pixeln laufen die Reihen der Mauer durch, aber die Ziegel haben falsche Längen.
- Ein gewöhnlicher Quilt zwei mal zwei zeigt Kanten in der Mitte, ein nahtloser keine.
- Zeiten (gemessen, Mauer, Blöcke von 24 Pixeln, acht mal acht): Python etwa 7 Sekunden, Ruby etwa 6, Dart unter einer halben Sekunde.
- Das Titelbild setzt drei Fotos mit Blöcken aus ihnen selbst fort, mit numpy (<code>bilder/teaser.py</code>); der eine rote Kiesel taucht dabei mehrmals auf, die Wiederholung aus Abschnitt 2.3.

#### Was schiefgeht

- **Das Bild bleibt schwarz oder hat schwarze Streifen:** <code>quilt</code> setzt Blöcke im Abstand <code>size</code> statt <code>size - overlap</code>, oder das Bild ist zu klein angelegt.
- **Jeder Block ist derselbe:** <code>choose</code> gibt Fehler statt Indizes zurück, oder <code>pick</code> bekommt die Liste der Blöcke statt der Indizes.
- **Der Fehler ist zu groß:** Die Ecke zählt doppelt, wenn erst der linke und dann der obere Streifen ganz addiert wird.
- **<code>cut</code> läuft aus der Tabelle:** In Spalte 0 und in der letzten Spalte gibt es nur zwei Felder darüber.
- **Der Schnitt oben wirkt verkehrt:** Die Fehlerfläche oben braucht eine Zeile je Spalte des Blocks, also <code>e[j][i]</code>; mit <code>e[i][j]</code> schneidet der Weg senkrecht durch einen waagerechten Streifen.
- **Nahtlos, aber mit Kante:** Der rechte oder untere Streifen wird verglichen, aber nicht geschnitten, oder der Schnitt behält die falsche Seite: rechts vom Schnitt bleibt, was schon da ist.
