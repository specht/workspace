Das fünfte Paper des Journal Clubs: Lernende lesen John C. Harts »Sphere Tracing« (The Visual Computer, 1996) im englischen Original, aus seinem Manuskript von 1994, und bauen das Verfahren nach, das heute in vielen Szenen auf Shadertoy steckt. In Ruby, Python, Dart oder JS: Abstände zu Kugel, Boden und Torus (Anhang A), Vereinigung, Schnitt und Differenz mit Minimum und Maximum (Abschnitt 2.5), die Schleife aus Figure 1, die Zahl der Schritte als »work image«, die Normale aus sechs Werten (Abschnitt 4.1), Licht mit hartem Schatten, der superelliptische Blend (Anhang D.2) und eine Kugel mit Noise (Anhang F). Am Ende läuft die Szene als GLSL-Shader, mit einer Kugel, die in den Torus wandert. Neu gegenüber den ersten Papern: eine Schranke für die Steigung (Lipschitz) bestimmen und begründen, warum man durch sie teilt.

<table class='table'>
<tr><th>Ziele</th><td>Die Lernenden können danach<ul>
<li>einen Körper als Abstandsfunktion beschreiben und Körper mit Minimum und Maximum zusammensetzen,</li>
<li>erklären, warum ein Strahl genau so weit springen darf, wie der Abstand angibt, und wo er viele Schritte braucht,</li>
<li>für eine Funktion eine Schranke der Steigung bestimmen und begründen, warum man durch sie teilen muss,</li>
<li>eine Rechnung für jedes Pixel in einen Fragment-Shader übertragen.</li>
</ul></td></tr>
<tr><th>Voraussetzungen</th><td>Das erste Paper, <a href='/median-cut-dithering'>Median Cut und Dithering</a>, und <a href='/perlin-noise'>Perlin Noise</a> (die Lava nimmt Noise). Für den Shader am Ende genügt, was die Seite sagt; wer die Aktivität <a href='/glsl'>GLSL</a> kennt, hat Raymarching dort schon gesehen, mit Kugel, weichem Minimum und weichen Schatten, und ist schneller. Vektoren mit Skalarprodukt und Länge (Handbuch <a href='/reference/vektoren'>Vektoren</a>). Eine der vier Sprachen mit Funktionen, die Funktionen als Werte bekommen (die Szene als Argument von <code>trace</code>).</td></tr>
<tr><th>Sprache</th><td>Ruby oder Python stellst du auf der <a href='/klasse'>Klassenseite</a> ein, auch Dart oder JS an die erste Stelle. Eine Aufgabe, in einer Sprache gelöst, gilt in jeder. Der Shader ist für alle GLSL.</td></tr>
<tr><th>Ablauf</th><td><ul>
<li><b>1. Doppelstunde:</b> der Fund, wie weit der Strahl springen darf, der erste Durchgang, Einrichten, Kugel, Boden, Torus, Vereinigung, Schnitt und Differenz.</li>
<li><b>2. Doppelstunde:</b> <code>trace</code> nach Figure 1, das Bild der Entfernungen, wo die meisten Schritte nötig sind, das »work image«, die Normale, Licht und Schatten.</li>
<li><b>3. Doppelstunde:</b> der Blend und sein Loch, die Steigung √2, durch √2 teilen, Lava mit Noise und durch 2,5 teilen.</li>
<li><b>4. Doppelstunde:</b> der Shader mit der wandernden Kugel, EPSILON und FAR, Steckbrief; für Schnelle weiche Schatten und eine eigene Szene.</li>
</ul></td></tr>
<tr><th>Dateien</th><td>Alles in <code>/workspace/spheres</code>: <code>tracing.rb</code>, <code>.py</code>, <code>.dart</code> oder <code>.js</code> (oben gegeben: Vektoren, Noise im Raum, <code>box</code>, die Szene, <code>blended</code> noch ohne Teilen). In Ruby, Python und Dart dazu <code>run.rb</code>, <code>run.py</code> oder <code>run.dart</code>, das <code>result.png</code> schreibt (Ruby braucht <code>gem install chunky_png</code>, Dart <code>dart pub get</code>); in JS <code>index.html</code> und <code>viewer.js</code> mit »Go Live«. Für den Shader <code>tracing.frag</code> und <code>tracing.html</code>, eine Seite nach dem Vorbild des GLSL-Starters mit der Maus als <code>iMouse</code> (nur WebGL 2).</td></tr>
<tr><th>Prüfung</th><td><ul>
<li>Dreizehn Aufgaben rufen Funktionen aus <code>spheres/tracing.*</code> im Workspace auf, mit Punkten, deren Ergebnis feststeht, gerundet auf drei Stellen, <code>trace</code> auf zwei; darunter Punkte innen (negativ), ein Strahl nach oben (trifft nichts), ein Punkt im Schatten der Kugel und ein Blend weit weg vom zweiten Körper (genau der erste Abstand). <code>steps</code> zählt jeden Wert der Abstandsfunktion; so steht es in der Aufgabe, damit zwei richtige Lösungen nicht um eins auseinanderliegen.</li>
<li>Zwei Aufgaben lesen <code>tracing.frag</code>: Er muss sich übersetzen lassen, und die Teile müssen darin stehen.</li>
<li>Zwei Zahlen (die Steigung des Blends, die Zahl, durch die man die Lava teilt), zwei Fragen zum Text, zwei Vorhersagen, drei Reflexionen, eine davon für Schnelle.</li>
</ul></td></tr>
</table>

#### Was das Paper sagt und was die Seite daraus macht

- **Das Manuskript:** Springers Fassung ist nicht frei; Hart hat sein Manuskript vom Juli 1994 bei ResearchGate hochgeladen. Nummern von Gleichungen, Abschnitten und Figures auf der Seite folgen dem Manuskript.
- **Die Achse des Torus:** Gleichung (27) dreht den Torus um die z-Achse; auf der Seite liegt er flach um die y-Achse, weil y nach oben zeigt.
- **ε und D:** Figure 1 nennt keine Zahlen; die Programme nehmen 0,001 und 30. Die Reflexion »EPSILON und FAR« fragt, was sich mit anderen Zahlen ändert.
- **Der Blend ist keine Schranke:** In der Szene der Seite gibt er an manchen Stellen bis zu 20 Prozent mehr an als den wirklichen Abstand (nachgemessen), und Strahlen springen durch die Haut; man sieht einen dunklen Fleck. Hart schreibt nur, er gebe mindestens 70 Prozent an. Innen ist der Blend mit p = 2 und gleichen Radien \\(r - \\sqrt{(r - a)^2 + (r - b)^2}\\) für die Abstände a und b; seine Steigung ist höchstens √2, wenn beide Abstände in dieselbe Richtung steigen. Geteilt durch √2 ist er eine Schranke (Satz 1).
- **Noise:** gegeben, in drei Dimensionen wie bei Perlin mit der Kurve \\(3t^2 - 2t^3\\). Seine Steigung blieb in 200.000 Stichproben unter 2,3; die Seite nimmt 2,5 und sagt, dass es gemessen ist. Hart nennt für sein Noise 3; die Seite nimmt ihre eigene Zahl.
- **Licht:** Hart sagt nur, sein Programm brauche eine Normale zum Schattieren; Lambert mit einem Mindestwert von 0,2 und einem harten Schatten setzt die Seite fest. Weiche Schatten nach Quilez (um 2010) sind das Extra; Hart verspricht sie über Kegel (Abschnitt 3), die Seite baut die Kegel nicht.

#### Die Bilder

- Das Bild der Entfernungen zeigt Kugel und Torus in Grau, sobald <code>trace</code> stimmt; das »work image« zeigt Rot am Horizont und an den Rändern, Blau überall sonst.
- Ohne Teilen hat der Blend einen dunklen Fleck in der Haut und die Lava schwarze Löcher; mit Teilen sind beide weg.
- Zeiten (gemessen): Ruby und Python etwa eine Sekunde für 160 × 120, die Lava etwa vier; Dart 0,6 Sekunden für 320 × 240; JS im Browser 0,2 Sekunden für 320 × 240. Der Shader rechnet viele Bilder in der Sekunde.
- Das Titelbild zeigt drei Körper der Seite, Blend, Lava und Differenz, gezeichnet mit numpy (<code>bilder/teaser.py</code>), mit weichen Schatten und 3 × 3 Strahlen je Pixel.

#### Was schiefgeht

- **Das Bild bleibt Himmel:** <code>trace</code> gibt nie ein t zurück, oft weil der Vergleich mit <code>EPSILON</code> fehlt oder <code>t</code> nicht um den Abstand wächst.
- **Alles ist im Schatten:** Der Strahl zum Licht beginnt auf der Fläche statt bei <code>p + 0.01 · n</code> und trifft sie sofort selbst.
- **Der Torus steht senkrecht:** x und y statt x und z beim Abstand zur Mittellinie.
- **<code>difference</code> schneidet nichts aus:** <code>max(a, b)</code> statt <code>max(a, -b)</code>.
- **Python: die Szene als Argument:** <code>trace(eye, d, scene())</code> statt <code>trace(eye, d, scene)</code>; die Funktion selbst wird übergeben. Ruby braucht dafür <code>method(:scene)</code>.
- **Dart: <code>trace</code> gibt <code>double?</code>:** Der Rückgabewert kann <code>null</code> sein; vor dem Rechnen prüfen.
- **GLSL: eine Meldung über <code>int</code> und <code>float</code>:** eine ganze Zahl wie <code>1</code> statt <code>1.0</code>; die Vorschau nennt die Zeile.
