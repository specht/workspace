Das erste Paper des Journal Clubs: Lernende lesen Paul Heckberts »Color Image Quantization for Frame Buffer Display« (SIGGRAPH 1982) im englischen Original und bauen es nach, in Ruby, Python, Dart oder JavaScript. Die Abstandsfunktion, die nächste Farbe, der Popularity Algorithm, der Median Cut in vier kleinen Funktionen und das Dithering mit Heckberts drei Gewichten; nach jedem Schritt sehen sie, was die eigenen Funktionen aus zwei Fotos machen: einer Straße in Tokio voller Leuchtschilder und einem Polarlicht. In JavaScript zeigt das eine fertige Seite im Browser, in den anderen Sprachen ein mitgeliefertes Programm, das <code>result.png</code> schreibt. Nebenbei lernen sie, wie ein Paper aufgebaut ist und wie man es in Durchgängen liest ([Ein Paper lesen](/reference/papers)).

<table class='table'>
<tr><th>Ziele</th><td>Die Lernenden können danach<ul>
<li>ein englisches Paper in mehreren Durchgängen lesen und die Stellen finden, die sie zum Nachbauen brauchen,</li>
<li>eine Formel und einen Pseudocode aus dem Paper in eine Funktion übersetzen,</li>
<li>erklären, wie Median Cut eine Palette wählt und warum dabei kleine bunte Flächen verloren gehen,</li>
<li>Dithering als Verteilen eines Fehlers beschreiben und begründen, wo es versagt,</li>
<li>Stellen benennen, an denen das Paper eine Entscheidung offen lässt, und eine eigene begründen.</li>
</ul></td></tr>
<tr><th>Voraussetzungen</th><td>Eine der vier Sprachen mit Funktionen, Listen, Schleifen und Sortieren nach einem Schlüssel; ein Hash, Dictionary oder eine <code>Map</code> erklärt der Tipp. Englisch auf dem Niveau der Oberstufe: Das Paper ist sachlich und kurz, Fachwörter stehen auf der Handbuch-Seite.</td></tr>
<tr><th>Sprache</th><td>Ruby oder Python stellst du auf der <a href='/klasse'>Klassenseite</a> unter »Sprachen der Klasse« ein; dort kannst du auch Dart oder JavaScript an die erste Stelle setzen. Eine Aufgabe, in einer Sprache gelöst, gilt in jeder. JavaScript führt später zu GLSL und WebGL, wo der Journal Club in Shader geht.</td></tr>
<tr><th>Ablauf</th><td><ul>
<li><b>1. Doppelstunde:</b> der Fund, die Vorhersage, der erste Durchgang durch das Paper, Einrichten, Abstand, nächste Farbe, das Bild mit acht festen Farben.</li>
<li><b>2. Doppelstunde:</b> Phase 1 und der Popularity Algorithm, die verlorenen Leuchtschilder; der Median Cut bis <code>average</code>.</li>
<li><b>3. Doppelstunde:</b> <code>medianCut</code>, der Vergleich bei 16 und 256 Farben, das Dithering nach dem Pseudocode.</li>
<li><b>4. Doppelstunde:</b> Wo das Paper schweigt (welche Box als nächste, die Schlieren), was danach kam, der Steckbrief; für Schnelle die Gewichte aus dem Lehrbuch und Lloyds Verbesserung.</li>
</ul></td></tr>
<tr><th>Dateien</th><td>Alles in <code>/workspace/colors</code>: <code>street.png</code> und <code>aurora.png</code> (je 1000 × 666 Pixel, von Wikimedia Commons: Basile Morin, CC BY-SA 4.0, und Stephan Sprinz, CC BY 4.0; die Seite nennt beide) und <code>quantize.rb</code>, <code>.py</code>, <code>.dart</code> oder <code>.js</code> mit zehn leeren Funktionen. Dazu in Ruby, Python und Dart <code>run.rb</code>, <code>run.py</code> oder <code>run.dart</code>, das ein Foto liest, die Funktionen aufruft und <code>result.png</code> schreibt (Ruby braucht <code>gem install chunky_png</code>, Dart <code>dart pub get</code> mit <code>pubspec.yaml</code>, Python hat Pillow im Workspace); in JavaScript <code>index.html</code> und <code>viewer.js</code>, eine Seite, die mit »Go Live« in der Vorschau läuft. Was mitgeliefert wird, braucht niemand zu ändern.</td></tr>
<tr><th>Prüfung</th><td><ul>
<li>Dreizehn Aufgaben rufen Funktionen aus <code>colors/quantize.rb</code>, <code>.py</code>, <code>.dart</code> oder <code>.js</code> im Workspace auf, als Gast, der nichts verändern kann, mit kleinen Farblisten, deren Ergebnis feststeht.</li>
<li>Vier Aufgaben fragen nach dem Text des Papers (Phasen, Bits, die Richtung des Schnitts) und nach dem, was die Bilder zeigen; eine Vorhersage am Anfang.</li>
<li>Drei Reflexionen: warum keine Wurzel, welche Box als nächste, der Steckbrief.</li>
</ul></td></tr>
</table>

#### Was das Paper sagt und was die Seite daraus macht

- **Dithering mit drei Gewichten:** Heckberts Pseudocode auf Seite 303 verteilt den Fehler zu 3/8 nach rechts, zu 3/8 nach unten und zu 1/4 schräg nach unten, und er nennt es Floyd-Steinberg. Die vier Gewichte, die heute in Lehrbüchern stehen (7/16, 3/16, 5/16, 1/16), stehen nicht im Paper; die Aufgabe »Die Gewichte aus dem Lehrbuch« lässt beide vergleichen. Ein guter Anlass für die Frage, wem man glaubt: dem Paper, dem Lehrbuch oder dem eigenen Versuch.
- **Welche Box als nächste:** Das Paper sagt nur, der Schritt werde »recursively applied until K boxes are generated«. Die Aufgabe legt sich fest (die Box mit den meisten Farben), damit die Prüfung ein Ergebnis kennt; die Reflexion danach fragt nach anderen Regeln. Die Prüfung von <code>medianCut</code> benutzt nur Beispiele, bei denen jede vernünftige Regel dasselbe ergibt.
- **Phase 1:** Heckbert rundet jede Zahl vorher auf 5 Bit, um Speicher zu sparen, auch für den Median Cut. Die Seite tut das nur für den Popularity Algorithm, wo es nötig ist: Ohne Runden käme in einem Foto fast jede Farbe nur einmal vor.
- **Die Grenze bei 0 und 255:** steht nicht im Paper. Heckbert ahnt das Problem (die Farben müssten innerhalb der Palette mischbar sein); mit 4 Farben zeigen die Schlieren es deutlich. Die Prüfung von »Dithering« nimmt eine Lösung mit und ohne Grenze an, »Die Schlieren« nur die mit.

#### Die Bilder

- Mit acht festen Farben wird fast alles Gelb, Rot oder Weiß.
- Mit acht festen Farben leuchten die Schilder der Straße noch, alles andere wird schwarz; das Polarlicht wird zu wenigen grellen Flächen.
- Der Popularity Algorithm gibt bei 16 Farben der Nacht lauter fast gleiche dunkle Töne, und die Schilder verschwinden ganz.
- Median Cut lässt die Schilder schon bei 16 Farben leuchten. Das Polarlicht zerfällt dagegen in breite Streifen, die auch bei 256 Farben nur schmaler werden: die Brücke zum Dithering.
- Dithering lässt die Streifen im Polarlicht verschwinden; ohne Grenze laufen bei 4 Farben von den Schildern und vom Polarlicht Schlieren durchs Bild.
- Die Zeiten für 256 Farben mit Dithering: JavaScript und Dart rechnen mit den 666 000 Pixeln des ganzen Fotos in wenigen Sekunden (Dart gemessen 4,5 s). Ruby und Python verkleinern das Foto auf 500 Pixel Breite (166 500 Pixel) und brauchen trotzdem etwa 20 und 30 Sekunden, mit 16 Farben 2 bis 3 Sekunden. Heckberts VAX 11/780 brauchte für 256 Farben bei einem Bild von 512 × 486 Pixeln unter einer Minute: ein Anlass, über 44 Jahre Rechenleistung zu sprechen.

#### Was schiefgeht

- **JavaScript: Die Seite zeigt nur das Original:** Sie wurde direkt geöffnet statt über »Go Live«; ein Browser lädt die Pixel eines Bildes aus einer Datei nicht in ein Canvas.
- **Ruby: <code>cannot load such file -- chunky_png</code>:** <code>gem install chunky_png</code> fehlt.
- **Dart: <code>Couldn't resolve the package 'image'</code>:** <code>dart pub get</code> fehlt, oder es lief in einem anderen Ordner als <code>pubspec.yaml</code>.
- **Dart: ein Typfehler mit <code>double</code> und <code>int</code> in <code>dither</code>:** Die Kopie der Pixel braucht Kommazahlen, denn der Fehler wird in Bruchteilen verteilt; der Tipp sagt es.
- **JavaScript: »Maximum call stack size exceeded«:** <code>Math.max(...werte)</code> mit 666 000 Werten. Die Seite und der Tipp zu <code>longestSide</code> sagen es; eine Schleife hilft.
- **JavaScript und Dart: <code>popularity</code> gibt bei 16 Farben nur eine oder zwei zurück:** Die Farben wurden als Arrays in eine <code>Map</code> gesteckt; zwei Arrays mit gleichem Inhalt sind verschiedene Schlüssel.
- **Python: <code>TypeError: unhashable type: 'list'</code> in <code>popularity</code>:** Eine Liste taugt nicht als Schlüssel eines Dictionarys; ein Tupel schon.
- **<code>split</code> verändert die Liste:** <code>sort</code> (JavaScript, Dart), <code>sort!</code> (Ruby) und <code>list.sort()</code> (Python) sortieren an Ort und Stelle; die Prüfung verlangt eine Kopie.
- **<code>dither</code> verändert das Foto:** Es wurde in <code>pixels</code> selbst gerechnet statt in einer Kopie; in JavaScript rechnet der nächste Aufruf auf der Seite dann mit dem veränderten Foto.
- **Ein Wert wie 80,5 bei <code>average</code>:** Das Runden fehlt.

#### Eine Sitzung als Journal Club

Wer mag, schließt mit einer Sitzung wie an der Universität: Zwei oder drei Lernende stellen das Paper in zehn Minuten vor, mit ihrem Steckbrief und ihren Bildern, und leiten die Diskussion. Fragen dafür: Würde das Paper heute angenommen? Was hat Heckbert gemessen, was nur angesehen? Welche seiner offenen Fragen hat das Dithering mit Grenze beantwortet, welche nicht?
