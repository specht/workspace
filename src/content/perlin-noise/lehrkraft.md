Das zweite Paper des Journal Clubs: Lernende lesen Ken Perlins »An Image Synthesizer« (SIGGRAPH 1985) im englischen Original und bauen sein Noise nach, in Ruby, Python, Dart oder JavaScript: die glatte Kurve, die Gleichung eines Gitterpunkts, Noise, die Oktaven, die Turbulenz aus dem Anhang, eine Farbkurve und daraus Perlins Marmor, Wolken und Corona. Am Ende bringen sie Noise und Turbulenz in einen GLSL-Shader und lassen die Corona wandern wie Perlins `moving_corona`. Neu gegenüber dem ersten Paper: Das meiste des Papers handelt von etwas anderem (seiner Sprache, dem Pixel Stream Editor), und es sagt viel weniger, als man zum Nachbauen braucht.

<table class='table'>
<tr><th>Ziele</th><td>Die Lernenden können danach<ul>
<li>in einem Paper die Abschnitte finden, die sie zum Nachbauen brauchen, auch wenn der größte Teil von etwas anderem handelt,</li>
<li>Noise als Mischung linearer Gleichungen auf einem Gitter erklären und programmieren, mit einer glatten Kurve, die sie aus Werten und Steigungen an den Enden bestimmen,</li>
<li>Oktaven und Turbulenz unterscheiden und begründen, woher die Kanten der Turbulenz kommen,</li>
<li>eine Funktion für jedes Pixel in einen Shader übertragen.</li>
</ul></td></tr>
<tr><th>Voraussetzungen</th><td>Das erste Paper, <a href='/median-cut-dithering'>Median Cut und Dithering</a>, für das Lesen in Durchgängen und die Arbeit mit Runner und Bild. Eine der vier Sprachen mit Funktionen, Schleifen und Listen; Ableitungen von Polynomen für die Kurve (die Tipps rechnen den Weg vor). Für den Shader genügt, was die Seite sagt; wer die Aktivität <a href='/glsl'>GLSL</a> kennt, ist schneller.</td></tr>
<tr><th>Sprache</th><td>Ruby oder Python stellst du auf der <a href='/klasse'>Klassenseite</a> unter »Sprachen der Klasse« ein, auch Dart oder JavaScript an die erste Stelle. Eine Aufgabe, in einer Sprache gelöst, gilt in jeder. Der Shader ist für alle GLSL.</td></tr>
<tr><th>Ablauf</th><td><ul>
<li><b>1. Doppelstunde:</b> der Fund, die Vorhersage, der erste Durchgang (drei Eigenschaften, Reihenfolge), Einrichten, <code>fade</code> erst geradlinig, <code>lerp</code>, <code>corner</code>.</li>
<li><b>2. Doppelstunde:</b> Noise, geradlinig gemischt, und das Bild mit seinen Kanten; das Gleichungssystem für die glatte Kurve, <code>fade</code> neu, das Bild noch einmal; warum Mischen und Auswerten vertauscht werden dürfen; Oktaven und Turbulenz, der Unterschied im Bild.</li>
<li><b>3. Doppelstunde:</b> die Farbkurve, langweiliger Marmor, Marmor, Wolken, Corona.</li>
<li><b>4. Doppelstunde:</b> der Shader, die wandernde Corona; Wo das Paper schweigt, was danach kam, der Steckbrief; für Schnelle die Kurve von 2002 und ein eigenes Holz.</li>
</ul></td></tr>
<tr><th>Dateien</th><td>Alles in <code>/workspace/perlin</code>: <code>textures.rb</code>, <code>.py</code>, <code>.dart</code> oder <code>.js</code>. Sie beginnen mit dem Gegebenen: einer Tabelle von Zufallszahlen, <code>lattice</code> und drei Farblisten. In Ruby, Python und Dart dazu <code>run.rb</code>, <code>run.py</code> oder <code>run.dart</code>, das eine Textur in <code>result.png</code> zeichnet (Ruby braucht <code>gem install chunky_png</code>, Dart <code>dart pub get</code>); in JavaScript <code>index.html</code> und <code>viewer.js</code> mit »Go Live«. Für den Shader <code>noise.frag</code> und <code>shader.html</code>, eine Kopie der Seite aus dem GLSL-Starter, die einen Shader im ganzen Fenster zeigt.</td></tr>
<tr><th>Prüfung</th><td><ul>
<li>Dreizehn Aufgaben rufen Funktionen aus <code>perlin/textures.*</code> im Workspace auf, als Gast, der nichts verändern kann, und vergleichen auf drei Stellen gerundet; Farben auf ganze Zahlen. Eine prüft, ob Noise an einer Grenze zwischen zwei Zellen keinen Sprung macht.</li>
<li>Zwei Aufgaben lesen <code>noise.frag</code>: Der Shader muss sich übersetzen lassen, und bestimmte Teile müssen darin stehen (die Kurve, <code>lattice</code>, <code>floor</code>, <code>fade</code>, der Betrag, <code>iTime</code>). Ob die Corona schön aussieht, sieht man in der Vorschau.</li>
<li>Eine Rechnung: Aus den vier Bedingungen an die Kurve stellen die Lernenden ein Gleichungssystem auf und geben den Koeffizienten von \\(t^3\\) ein (−2); die Tipps führen in drei Stufen hin. Vorher haben sie Noise mit einem geradlinigen <code>fade</code> gebaut und im Bild die Kanten an den Gitterlinien gesehen; die Prüfung von <code>noise</code> nimmt nur Punkte auf ganzen und halben Stellen der Zelle, wo beide Kurven dasselbe geben, und lässt beides gelten. Danach schreiben sie <code>fade</code> mit ihrem Polynom. Die Kurve mit ihrer Formel zeigt die Seite erst, wenn <code>fade</code> gelöst ist.</li>
<li>Zwei Fragen zum Text, zwei Vorhersagen, zwei Fragen zum Bild (die Kanten von Noise ohne glatte Kurve, die Kanten der Turbulenz), vier Reflexionen, eine davon für Schnelle.</li>
</ul></td></tr>
</table>

#### Was das Paper sagt und was die Seite daraus macht

- **Drei statt zwei Dimensionen:** Perlins Noise ist eine Funktion des Raums; daraus macht er »solid texture«, Gegenstände, die wie aus dem Material geschnitzt aussehen (die Marmorvase). Für flache Bilder genügen zwei Dimensionen; die Reflexion »Drei Dimensionen« fragt, was dabei verloren geht.
- **Wert und Gradient:** Bei Perlin hat jeder Gitterpunkt eine lineare Gleichung mit Gradient und Wert. Seine späteren Fassungen und die meisten Programme lassen den Wert weg, Noise ist dann auf dem Gitter 0. Die Seite folgt dem Paper; die Vorhersage »Genau auf dem Gitter« hängt daran.
- **Die Hashfunktion:** Perlin sagt nur, H sei am besten eine Hashfunktion. Damit alle Sprachen dieselben Zahlen haben und die Prüfungen ein Ergebnis kennen, gibt die Seite eine Tabelle aus <code>random.Random(1985)</code> vor (Gradient durch 128, Wert durch 256). Der Shader nimmt eine Formel mit <code>sin</code> und <code>fract</code>, die Bilder unterscheiden sich darum.
- **Die Kurve:** »eg. cubic polynomial«, ohne welches. Aus den vier Bedingungen ergibt sich \\(3t^2 - 2t^3\\); Perlin hat sie 2002 durch \\(6t^5 - 15t^4 + 10t^3\\) ersetzt (das Extra »Noch glatter«).
- **Koeffizienten oder Werte:** Perlin mischt die Koeffizienten und wertet dann aus, die Seite wertet aus und mischt. Das ist dasselbe, weil das Auswerten linear in den Koeffizienten ist; ein guter Moment für Linearität.
- **Die Texturen:** Perlins Formeln (<code>sin(point[1] + turbulence(point))</code>, <code>color_of_corona(radius + turbulence(v))</code>) ohne Zahlen; Frequenzen und Farben setzt die Seite fest, damit die Prüfungen sie kennen.

#### Die Bilder

- <code>noise</code> zeigt weiche Flecken in einer Größe, an manchen Stellen ahnt man das Gitter. <code>fractal</code> hat Einzelheiten in allen Größen. <code>turbulence</code> hat zusätzlich scharfe dunkle Linien.
- Zeiten: Ruby und Python zeichnen 300 × 300 Pixel in etwa 1,5 Sekunden, Dart 400 × 400 in 0,2 Sekunden, JavaScript im Browser in unter 0,2 Sekunden (gemessen im Workspace und im Browser).
- Im Shader leuchtet bis zu den ersten Funktionen eine glatte Scheibe, Perlins <code>smooth_corona</code>; mit Turbulenz lodert sie, mit <code>iTime</code> wandert sie nach außen. Dabei wandert ein glatter Ring nach außen: Auf dem Kreis mit dem Radius <code>iTime * 0.3</code> rechnen alle Punkte die Turbulenz an derselben Stelle aus, der Mitte, und innerhalb des Rings erscheint das Muster gespiegelt. Im Paper steckt derselbe Ausdruck; ein Anlass zu fragen, wie man es besser macht (eine dritte Dimension für die Zeit, wie unter »Wie geht es weiter?«).

#### Was schiefgeht

- **Noise springt an den Zellgrenzen:** Eine Ecke ist vertauscht, oder <code>corner</code> rechnet den Abstand zum falschen Gitterpunkt aus. Die Prüfung »Noise« sagt es mit einem Fall genau an einer Grenze.
- **Das Bild von <code>noise</code> bleibt kariert, auch mit der glatten Kurve:** <code>noise</code> mischt mit <code>x - ix</code> statt mit <code>fade(x - ix)</code>; dann ist Noise an den Gitterlinien weiter geknickt. Die Prüfung von <code>noise</code> merkt es nicht (auf halben Stellen ist beides gleich), die Bilder schon.
- **<code>turbulence</code> hört nicht auf:** <code>scale</code> wird verdoppelt statt halbiert, oder die Bedingung ist <code>scale &lt; pixel</code>.
- **<code>spline(1, …)</code> bricht ab:** Bei <code>t = 1</code> gibt es keine Farbe nach der letzten; der zweite Tipp sagt es.
- **Ruby: <code>Integer</code> statt Kommazahl:** <code>x / 2</code> mit einer ganzen Zahl teilt ganzzahlig; die Prüfungen rufen mit Kommazahlen auf, eigene Versuche oft nicht.
- **Dart: <code>pow</code> gibt <code>num</code>:** <code>pow(2, i).toDouble()</code> oder eine eigene Schleife.
- **GLSL: eine Meldung über <code>int</code> und <code>float</code>:** eine ganze Zahl wie <code>3</code> statt <code>3.0</code>; die Vorschau nennt die Zeile.
- **GLSL: die Schleife in <code>turbulence</code>:** Kann der Browser nur WebGL 1, verlangt GLSL eine Schleife mit fester Zahl von Runden; <code>for (int k = 0; k &lt; 12; k++)</code> mit einem <code>break</code>, sobald <code>scale</code> nicht mehr größer als <code>pixel</code> ist.

#### Eine Sitzung als Journal Club

Wer mag, stellt die beiden Paper einander gegenüber: Heckbert beschreibt ein Verfahren fast vollständig und misst, was es leistet; Perlin zeigt eine Idee auf einer halben Seite und viele Bilder. Fragen dafür: Welches Paper war leichter nachzubauen, und warum? Welches würde man heute eher annehmen? Was wäre Perlins Paper ohne seine Bilder?
