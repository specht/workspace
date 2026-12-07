Das vierte Paper des Journal Clubs: Lernende lesen Thaddeus Beiers und Shawn Neelys »Feature-Based Image Metamorphosis« (SIGGRAPH 1992) im englischen Original und bauen das Morphing nach, mit dem Pacific Data Images die Verwandlungen in Michael Jacksons »Black or White« (1991) machte. In Ruby, Python, Dart oder JS: u und v zu einer Linie (Gleichungen 1 und 2), der Punkt zu u und v an einer anderen Linie (3), der Abstand zu einer Strecke (die Fußnote), das Gewicht (4), der Pseudocode für viele Linien, die wandernden Linien und das Überblenden. Am Ende läuft derselbe Morph als GLSL-Shader auf dem Grafikchip, hin und zurück. Neu gegenüber den ersten Papern: Gleichungen und Pseudocode in die eigene Sprache übersetzen.

<table class='table'>
<tr><th>Ziele</th><td>Die Lernenden können danach<ul>
<li>Gleichungen und Pseudocode aus einem Paper in Code übersetzen, mit der Schreibweise des Papers (fette Punkte, gestrichene Größen),</li>
<li>einen Punkt relativ zu einer Linie beschreiben (Skalarprodukt, senkrechter Vektor) und daraus einen Punkt an einer anderen Linie bestimmen,</li>
<li>erklären, warum man rückwärts rechnet (für jedes Pixel des Ziels die Stelle im Quellbild),</li>
<li>Gewichte nach Abstand mitteln und die Rolle der Konstanten a, b und p beschreiben,</li>
<li>eine Rechnung für jedes Pixel in einen Fragment-Shader übertragen,</li>
<li>Geister im Morph erkennen und mit Linien beheben.</li>
</ul></td></tr>
<tr><th>Voraussetzungen</th><td>Das erste Paper, <a href='/median-cut-dithering'>Median Cut und Dithering</a>. Vektoren mit Skalarprodukt und Länge (Handbuch <a href='/reference/vektoren'>Vektoren</a>). Eine der vier Sprachen mit Funktionen und Listen von Listen.</td></tr>
<tr><th>Sprache</th><td>Ruby oder Python stellst du auf der <a href='/klasse'>Klassenseite</a> ein, auch Dart oder JS an die erste Stelle. Eine Aufgabe, in einer Sprache gelöst, gilt in jeder. Der Shader ist für alle GLSL.</td></tr>
<tr><th>Ablauf</th><td><ul>
<li><b>1. Doppelstunde:</b> der Fund, Überblenden gegen Morph, der erste Durchgang, vorwärts oder rückwärts, Einrichten, <code>uv</code>, <code>sourcePoint</code>.</li>
<li><b>2. Doppelstunde:</b> der Abstand zur Strecke, das Gewicht, <code>warpPoint</code> nach dem Pseudocode, die Zahl der Rechnungen bei Beier und Neely.</li>
<li><b>3. Doppelstunde:</b> die wandernden Linien, Überblenden, das gewarpte Gesicht, b = 0; der Morph.</li>
<li><b>4. Doppelstunde:</b> der Shader, Geister, Steckbrief; für Schnelle die zweite Art, Linien zu bewegen.</li>
</ul></td></tr>
<tr><th>Dateien</th><td>Alles in <code>/workspace/morphing</code>: <code>morph.rb</code>, <code>.py</code>, <code>.dart</code> oder <code>.js</code> (oben gegeben: Vektoren und <code>perpendicular</code>), <code>face-a.png</code> und <code>face-b.png</code> (256 × 256, zwei erzeugte Porträts) und <code>lines.json</code> mit 57 Linienpaaren. In Ruby, Python und Dart dazu <code>run.rb</code>, <code>run.py</code> oder <code>run.dart</code>, das <code>result.png</code> schreibt (Ruby braucht <code>gem install chunky_png</code>, Dart <code>dart pub get</code>); in JS <code>index.html</code> und <code>viewer.js</code> mit »Go Live«. Für den Shader <code>morph.frag</code> und <code>morph.html</code>, eine Seite nach dem Vorbild des GLSL-Starters, die zusätzlich die Gesichter als Texturen und die Linien lädt (nur WebGL 2).</td></tr>
<tr><th>Prüfung</th><td><ul>
<li>Acht Aufgaben rufen Funktionen aus <code>morphing/morph.*</code> im Workspace auf, mit kleinen Linien und Punkten, deren Ergebnis feststeht, gerundet auf drei Stellen; darunter Punkte unterhalb einer Linie (v negativ), vor P und hinter Q (der Abstand) und Linien, die in Ziel und Quelle gleich sind (nichts bewegt sich).</li>
<li>Zwei Aufgaben lesen <code>morph.frag</code>: Er muss sich übersetzen lassen, und die Teile müssen darin stehen.</li>
<li>Eine Zahl zum Text, eine Frage zum Text, zwei Vorhersagen, eine Frage zum Bild, zwei Reflexionen.</li>
</ul></td></tr>
</table>

#### Was das Paper sagt und was die Seite daraus macht

- **Die Gleichungen:** (1) bis (4) und der Pseudocode für viele Linien stehen fast wörtlich im Code; die Fußnote zum Abstand einer gerichteten Strecke ist <code>distanceToLine</code>. Die senkrechte Richtung darf links oder rechts sein, »as long as it is consistently used«; gegeben ist <code>perpendicular([x, y]) = [-y, x]</code>.
- **Die Konstanten:** Das Paper nennt Bereiche (a knapp über 0, b zwischen 0,5 und 2, p zwischen 0 und 1), keine Werte. Die Runner nehmen a = 1, b = 2, p = 0,5 für Bilder von 256 Pixeln.
- **Die Linien:** von Hand gesetzt, 57 Paare, auch auf Haar, Dutt, Lidern, Kragen und Saum; die erste Fassung mit 23 Linien zeigte Geister am Dutt und am Kragen. Das Paper lässt offen, welche Linien man setzt.
- **Die Linien bewegen:** Das Paper nennt zwei Arten, Endpunkte geradlinig oder Mitte, Richtung und Länge. Die Aufgaben nehmen die erste; die zweite ist das Extra.
- **Abtasten:** Die Runner nehmen das nächste Pixel des Quellbilds, der Shader mischt die vier nächsten (die Textur des Grafikchips); das Paper sagt dazu nichts.

#### Die Bilder

- Überblenden zeigt bei t = 0,5 zwei Gesichter übereinander; der Morph eine Frau von etwa 50.
- Ein Geist bleibt links neben dem Hals: der Pferdeschwanz des Mädchens, wo die alte Frau nur Hintergrund hat. Linien können ihn hinter den Hals ziehen, ganz verschwinden kann er nicht.
- Zeiten (gemessen im Workspace): Ruby und Python etwa 7 Sekunden für 128 × 128, Dart 0,6 Sekunden für 256 × 256, JS im Browser gut eine Sekunde für 256 × 256; der Shader rechnet viele Bilder in der Sekunde.

#### Die Porträts

Die beiden Gesichter sind mit einem Programm erzeugt, gleich ausgeleuchtet und von vorn, so wie das Paper es für gute Morphs voraussetzt; Personenrechte stehen ihnen nicht im Weg. Wer eigene Fotos morphen will, morpht sie nur im eigenen Workspace und nur mit Zustimmung der Menschen darauf.

#### Was schiefgeht

- **Python, Ruby: es dauert sehr lange:** Die Runner rechnen 128 × 128 Pixel mal 57 Linien mal zwei Bilder; mehr Linien oder größere Bilder machen es spürbar langsamer.
- **GLSL: <code>'linesA' : undeclared identifier</code>:** Die Zeilen mit <code>uniform</code> oben im Shader wurden gelöscht.

#### Eine Sitzung als Journal Club

Die vier Paper unterscheiden sich im Werkzeug, das sie dem Leser geben: Heckbert Pseudocode, Perlin eine halbe Seite, Reynolds Sätze, Beier und Neely Gleichungen und Pseudocode zugleich. Fragen dafür: Welches ließ sich am genauesten nachbauen? Was vom Ergebnis hängt an der Handarbeit der Linien, was am Verfahren? Darf man Gesichter morphen, die es gibt?
