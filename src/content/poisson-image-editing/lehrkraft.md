Das siebte Paper des Journal Clubs: Lernende lesen »Poisson Image Editing« von Patrick Pérez, Michel Gangnet und Andrew Blake (SIGGRAPH 2003) im englischen Original und lösen Gleichung (7) selbst, in Ruby, Python, Dart oder JS: die Nachbarn eines Pixels, ein Durchgang des Gauß-Seidel-Verfahrens, Durchgänge bis zur Ruhe, ein Loch mit der Membran gefüllt (Gleichung 2), der Laplace-Operator der Quelle und Seamless Cloning (Gleichungen 9 bis 11), dann die Überrelaxation, gemischte Gradienten (Gleichung 13), ein Bild grau bis auf ein Objekt (Figure 11) und eine Kachel (Figure 12). Die Mathematik bleibt bei Pixeln: Ein Pixel ist die Summe seiner Nachbarn plus die Führung, geteilt durch die Zahl der Nachbarn. Texture flattening und die Änderung der Beleuchtung erzählt die Seite nur.

<table class='table'>
<tr><th>Ziele</th><td>Die Lernenden können danach<ul>
<li>erklären, warum ein Ausschnitt ohne Rand in ein Bild passt, wenn man seine Unterschiede zwischen Nachbarn übernimmt und am Rand die Werte des Ziels festhält,</li>
<li>ein großes Gleichungssystem mit einem iterativen Verfahren lösen und begründen, wann man aufhört,</li>
<li>an gemessenen Zahlen von Durchgängen erklären, was die Überrelaxation bewirkt und warum ein zu großes ω schadet,</li>
<li>Grenzen eines Verfahrens an Beispielen benennen: der verschwommene Fleck der Membran, die Farbverschiebung beim Entfärben, der weiche Streifen der Kachel.</li>
</ul></td></tr>
<tr><th>Voraussetzungen</th><td>Das sechste Paper, <a href='/image-quilting'>Image Quilting</a>: ein Bild als Liste von Zeilen, ein Paper lesen, nahtlose Kacheln. Zweifach verschachtelte Schleifen. Gradienten und der Laplace-Operator werden auf der Seite an Pixeln erklärt, ohne Ableitungen.</td></tr>
<tr><th>Sprache</th><td>Ruby oder Python stellst du auf der <a href='/klasse'>Klassenseite</a> ein, auch Dart oder JS an die erste Stelle. Eine Aufgabe, in einer Sprache gelöst, gilt in jeder.</td></tr>
<tr><th>Ablauf</th><td><ul>
<li><b>1. Doppelstunde:</b> der Fund, das Paper, Einrichten, die Nachbarn, ein Durchgang, bis sich nichts mehr ändert, der Mond und die Eisscholle.</li>
<li><b>2. Doppelstunde:</b> der Laplace-Operator der Quelle, welche Farbe der Ballon bekommt, Klonen (Wasser von daneben, der Ballon), Überrelaxation und die Zahlen der Durchgänge.</li>
<li><b>3. Doppelstunde:</b> Text auf der Mauer, gemischte Gradienten, grau bis auf die Telefonzelle, die Kachel, über 255, Steckbrief; für Schnelle der rote Ballon und eine eigene Montage.</li>
</ul></td></tr>
<tr><th>Dateien</th><td>Alles in <code>/workspace/poisson</code>: <code>poisson.rb</code>, <code>.py</code>, <code>.dart</code> oder <code>.js</code> (oben gegeben: <code>channel</code>, <code>combine</code>, <code>grid</code>, die Masken <code>box</code> und <code>ellipse</code>, <code>grey</code>, <code>LIMIT = 0.01</code>, <code>MAX_SWEEPS = 5000</code> und <code>OMEGA = 1.0</code>, das die Lernenden im Kapitel zur Überrelaxation selbst ändern) und sieben Bilder, höchstens 320 Pixel breit: der See, der Ballon allein und mit dem Mond, die Telefonzelle, die Mauer, das Wort auf Papier und die Kaffeebohnen. In Ruby, Python und Dart dazu <code>run.rb</code>, <code>run.py</code> oder <code>run.dart</code>, das <code>result.png</code> schreibt (Ruby braucht <code>gem install chunky_png</code>, Dart <code>dart pub get</code>); in JS <code>index.html</code> und <code>viewer.js</code> mit »Go Live«.</td></tr>
<tr><th>Prüfung</th><td><ul>
<li>Zehn Aufgaben rufen Funktionen aus <code>poisson/poisson.*</code> im Workspace auf, mit kleinen Kanälen aus ganzen Zahlen und kleinen Bildern aus einer Formel (10 Zeilen, 12 Spalten).</li>
<li>Die Prüfungen vergleichen Zahlen genau. Darum rechnen die Fälle für <code>sweep</code> einen oder zwei Durchgänge mit ganzen Zahlen abseits des Bildrands, wo jedes Ergebnis ein Vielfaches einer Potenz von ¼ ist, in jeder Reihenfolge des Addierens gleich; nach <code>solve</code> wird nur gerundet verglichen.</li>
<li><code>fill</code>, <code>clone</code>, <code>clone_mixed</code>, <code>decolor</code> und <code>tileable</code> geben in den Prüfungen dieselben Pixel mit jedem ω von 1 bis 1,95 (gesucht und im Generator geprüft): Eine Aufgabe bleibt gelöst, wenn später <code>OMEGA</code> geändert wird.</li>
<li>Die Reihenfolge der Nachbarn (links, rechts, oben, unten) und die der Pixel (Zeile für Zeile) stehen in den Aufgaben, weil Gauß-Seidel sonst andere Zwischenwerte gibt.</li>
<li>Eine Frage zum Text, vier Vorhersagen, fünf Reflexionen, zwei davon für Schnelle (»Eine eigene Montage« als Zusatz).</li>
</ul></td></tr>
</table>

#### Was das Paper sagt und was die Seite daraus macht

- **Gleichung (7) nach dem Pixel aufgelöst:** Hält man <code>f</code> außerhalb von Ω auf den Werten von <code>f*</code>, fallen die Summen über Nachbarn in Ω und auf dem Rand zusammen. Die Lernenden schreiben eine Funktion <code>sweep(f, mask, b)</code> für die Membran, das Klonen und die gemischten Gradienten; nur <code>b</code> ändert sich.
- **Wann man aufhört:** Das Paper sagt es nicht. Die Dateien hören auf, wenn sich in einem Durchgang kein Pixel mehr um 0,01 ändert.
- **Überrelaxation:** Das Paper nennt sie, aber kein ω. Gemessen am Ballon (roter Kanal): 978 Durchgänge mit ω = 1, 109 mit ω = 1,9; mit 1,95 mehr als mit 1,9, ab 2 wachsen die Fehler. Für kleine Bereiche ist 1,9 zu viel: Ein Bereich von 6 mal 5 Pixeln braucht damit 86 bis 99 Durchgänge je Kanal, mit ω = 1 nur 22 bis 32 (nachgezählt).
- **Werte über 255:** Klonen kann Werte außerhalb von 0 bis 255 ergeben; <code>combine</code> begrenzt sie. Das fragt die Reflexion »Über 255«.
- **Die Kachel:** Das Paper setzt Norden und Süden auf den Mittelwert beider, Osten und Westen ebenso. Die Ecken berühren kein Pixel von Ω; die Dateien geben ihnen den Mittelwert aller vier, und <code>tileable</code> lässt die letzte Zeile und Spalte weg, die danach der ersten gleichen.
- **Entfärben:** Die Telefonzelle steht in einer Straße, die schon fast grau ist. Mit dem Ballon vor tiefblauem Himmel wird der lila Ballon rot: Der Himmel wird grau, und dieselbe Verschiebung (etwa +70 Rot, −90 Blau) trifft das ganze Innere. Das ist die Aufgabe »Der rote Ballon«.

#### Die Bilder

- Die Membran entfernt den Mond spurlos, weil der Himmel um ihn gleichmäßig ist; bei der Eisscholle bleibt ein verschwommener Fleck, in dem die Spiegelungen aufhören. Mit Wasser von daneben, 50 Pixel nach rechts verschoben, laufen die Spiegelungen durch.
- Der Ballon wird im Abendhimmel rosa und orange: Seine Farbe kommt vom Rand.
- Mit <code>clone</code> steht das Wort auf einem verwaschenen Rechteck ohne Fugen (Figure 6 b), mit <code>clone_mixed</code> laufen die Fugen durch die Buchstaben (Figure 6 d).
- Die Kaffeebohnen zwei mal zwei zeigen Kanten; nach <code>tileable</code> springt die Helligkeit nicht mehr, aber ein weicher Streifen bleibt, wo der Rand aus dem Mittelwert zweier Zeilen entstand. Image Quilting macht es dort besser.
- Zeiten (gemessen): Die längsten Bilder (Text, gemischt, Telefonzelle) dauern in Python etwa 5 Sekunden, in Ruby 7 bis 8, in Dart gut eine Sekunde; der Ballon mit ω = 1 in Python etwa 8 Sekunden, mit 1,9 etwas über eine.
- Das Titelbild ist mit der Lösung gerechnet (<code>bilder/teaser.py</code>), die Bilder auf der Seite mit doppelter Größe (<code>bilder/ergebnisse.py</code>), die Zeichnungen mit <code>bilder/zeichnungen.py</code>; die Kurven der Überrelaxation sind gemessen.

#### Was schiefgeht

- **Das Bild ändert sich nicht:** <code>sweep</code> rechnet den neuen Wert aus, schreibt ihn aber nicht zurück, oder <code>solve</code> hört nach einem Durchgang auf, weil es die Änderung mit <code>></code> statt <code><</code> vergleicht.
- **Ganze Zahlen in Ruby:** Teilt man eine Summe ganzer Zahlen durch die Zahl der Nachbarn, rundet Ruby ab. <code>channel</code> gibt Kommazahlen; wer selbst Kanäle aus ganzen Zahlen baut, bekommt treppige Bilder.
- **Rand oder Ecke falsch:** <code>neighbors</code> gibt auch Nachbarn außerhalb des Bildes zurück; dann bricht das Programm am Bildrand ab oder rechnet in Python mit <code>f[-1]</code>, der letzten Zeile oder Spalte.
- **Gemischt, aber verwaschen:** In <code>clone_mixed</code> wird <code>b</code> erst nach <code>solve</code> berechnet, oder aus dem Kanal, den <code>solve</code> schon verändert hat.
- **ω über 2:** <code>solve</code> läuft bis <code>MAX_SWEEPS</code>, und in der Maske stehen fast nur schwarze und weiße Pixel (nachgeprüft mit ω = 2,1).
- **Die Kachel hat eine doppelte Zeile:** <code>tileable</code> gibt das ganze Bild zurück; die letzte Zeile ist dann gleich der ersten, und zwei mal zwei nebeneinander steht dieselbe Zeile zweimal hintereinander.

#### Für das Gespräch in der Klasse

- Pérez, Gangnet und Blake schreiben 2003, sie wüssten nicht, wie der Healing Brush von Photoshop funktioniert. Wie kann es sein, dass ein verbreitetes Werkzeug unveröffentlicht ist, und was ändert ein Paper daran?
- Ein Bild, das ohne sichtbare Spur verändert wurde: Woran erkennt man noch, dass es eine Montage ist?
