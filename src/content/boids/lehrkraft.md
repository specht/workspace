Das dritte Paper des Journal Clubs: Lernende lesen Craig Reynolds' »Flocks, Herds, and Schools: A Distributed Behavioral Model« (SIGGRAPH 1987) im englischen Original und bauen seinen Schwarm in JavaScript nach. Die Nachbarn, die drei Regeln (Collision Avoidance, Velocity Matching, Flock Centering), das Kürzen, Reynolds' Verteilen der Beschleunigung nach Wichtigkeit und ein Schritt des Fluges; eine fertige Seite lässt 150 Boids mit ihren Funktionen fliegen. Neu gegenüber den ersten beiden Papern: Das Verfahren steht nur in Sätzen da, ohne Formel und ohne Pseudocode; die Lernenden schreiben die Regeln zuerst selbst als Vorschrift auf.

<table class='table'>
<tr><th>Ziele</th><td>Die Lernenden können danach<ul>
<li>ein Verfahren, das nur in Worten beschrieben ist, als Vorschrift aufschreiben und programmieren,</li>
<li>Vektoren für Lage, Geschwindigkeit und Beschleunigung verwenden,</li>
<li>erklären, warum aus lokalen Regeln ohne Anführer ein Schwarm entsteht (Emergenz) und warum eine globale Mitte das zerstört,</li>
<li>zwei Arten, Wünsche zu verrechnen, vergleichen (Mittelwert und Verteilen nach Wichtigkeit),</li>
<li>den Aufwand von \(N^2\) Vergleichen einschätzen,</li>
<li>Entscheidungen benennen, die das Paper offen lässt (alle Zahlen, der Rand).</li>
</ul></td></tr>
<tr><th>Voraussetzungen</th><td>Das erste Paper, <a href='/median-cut-dithering'>Median Cut und Dithering</a>, für das Lesen in Durchgängen. JavaScript mit Funktionen, Objekten, Arrays und <code>filter</code>; Vektoren als Pfeile mit Länge und Richtung (die Handbuch-Seite <a href='/reference/vektoren'>Vektoren</a>).</td></tr>
<tr><th>Sprache</th><td>Nur JavaScript: Das Paper handelt von Bewegung, und die läuft im Browser. Ruby, Python und Dart gibt es hier nicht; ein Shader passt auch nicht, denn jeder Boid braucht seine Nachbarn.</td></tr>
<tr><th>Ablauf</th><td><ul>
<li><b>1. Doppelstunde:</b> der Fund, die Vorhersage, der erste Durchgang, die Zahl der Vergleiche, die drei Regeln als eigene Vorschrift; Einrichten, <code>neighbors</code>.</li>
<li><b>2. Doppelstunde:</b> <code>separation</code>, <code>alignment</code>, <code>cohesion</code>, <code>truncate</code>, warum kein Mittelwert, <code>combine</code>.</li>
<li><b>3. Doppelstunde:</b> <code>step</code>, der Schwarm, eine Regel weg, die Mitte des ganzen Schwarms, Wo das Paper schweigt (der Rand), was danach kam, der Steckbrief; für Schnelle der Raubvogel und die Fächer.</li>
</ul></td></tr>
<tr><th>Dateien</th><td>Alles in <code>/workspace/boids</code>: <code>boids.js</code> (oben vier gegebene Funktionen für Vektoren, darunter die sieben, die die Lernenden schreiben), <code>index.html</code> und <code>viewer.js</code>, eine Seite mit dem Schwarm, Schiebern für die drei Stärken und die Nachbarschaft, einer Wahl zwischen <code>combine</code> und einem gewichteten Mittelwert und der Mitte des ganzen Schwarms. Sie läuft mit »Go Live« in der Vorschau.</td></tr>
<tr><th>Prüfung</th><td><ul>
<li>Acht Aufgaben rufen Funktionen aus <code>boids/boids.js</code> mit <code>node</code> im Workspace auf, mit kleinen Schwärmen, deren Ergebnis feststeht, gerundet auf drei Stellen. Dabei: ein Boid genau am Rand der Nachbarschaft (gehört nicht dazu), ein Wunsch der Länge 0 vor einem langen, der Rand des Himmels in beide Richtungen, und ob <code>step</code> den alten Boid unverändert lässt.</li>
<li>Eine Zahl zum Text (Vergleiche bei 160 Boids), eine Vorhersage, drei Fragen zu dem, was der Schwarm zeigt, vier Reflexionen.</li>
</ul></td></tr>
</table>

#### Was das Paper sagt und was die Seite daraus macht

- **Drei Regeln, keine Formeln:** Reynolds beschreibt sie in Sätzen, »in order of decreasing precedence«. Die Aufgabe »Drei Regeln, programmierbar« lässt sie aufschreiben, bevor programmiert wird; die Aufgaben danach legen eine Fassung fest, damit die Prüfungen sie kennen.
- **Das Gewicht der Nachbarn:** Reynolds nahm zuerst den Abstand linear (»bouncy«), dann das Quadrat, passend zu Brian Partridges Messungen an Fischen (Einfluss umgekehrt proportional zum Quadrat oder zur dritten Potenz des Abstands). <code>separation</code> schiebt darum mit \(1/d^2\); <code>alignment</code> und <code>cohesion</code> mitteln ungewichtet, damit sie leicht nachzurechnen sind.
- **Das Verrechnen:** »prioritized acceleration allocation« ist das Herz des Papers und in <code>combine</code> fast wörtlich nachgebaut: zwei Summen, eine für den Vektor, eine für die Längen, der letzte Wunsch gekürzt. Der gewichtete Mittelwert steht zum Vergleich in der Seite.
- **Zwei statt drei Dimensionen:** Reynolds' Boids fliegen im Raum, neigen sich in Kurven (»banking«) und haben eine größte Beschleunigung als Bruchteil der größten Geschwindigkeit. Die Seite lässt die Neigung weg.
- **Alle Zahlen:** Das Paper nennt keine (Radius, Stärken, Geschwindigkeit). In <code>viewer.js</code> stehen ausprobierte: 150 Boids, Himmel 160 × 90 Körperlängen, Nachbarschaft 8, Höchstgeschwindigkeit 0,6 und größte Beschleunigung 0,04 Körperlängen je Schritt.
- **Der Rand:** Reynolds lenkt mit Zielen und Hindernissen; die Seite lässt die Boids am Rand auf der anderen Seite wieder hereinkommen. Die Reflexion »Der Rand des Himmels« fragt nach anderen Regeln.

#### Was der Schwarm zeigt

- Mit allen drei Regeln bilden sich nach einigen Sekunden Schwärme, die in eine Richtung fliegen, sich teilen und wieder vereinen.
- Ohne Collision Avoidance drängen sich die Boids zusammen, bis viele genau übereinander fliegen; es sieht aus, als wären es nur noch wenige.
- Ohne Velocity Matching bleiben lose Gruppen ohne gemeinsame Richtung; ohne Flock Centering fliegen alle in dieselbe Richtung, aber gleichmäßig verteilt.
- Mit der Mitte des ganzen Schwarms ziehen sich alle zu einem einzigen Schwarm zusammen, wie bei Reynolds' früher Fassung mit einer zentralen Kraft.
- Ein Schritt für 150 Boids dauert im Browser etwa eine Millisekunde (gemessen); Reynolds brauchte für 80 Boids etwa 95 Sekunden je Bild.

#### Was schiefgeht

- **Alle Boids verschwinden:** <code>step</code> gibt <code>NaN</code>; meist teilt <code>truncate</code> einen Vektor der Länge 0 durch 0.
- **Die Boids kleben am linken oder oberen Rand:** <code>x % width</code> ist in JavaScript für negative Zahlen negativ; der zweite Tipp zu »Ein Schritt« sagt es.
- **<code>neighbors</code> enthält den Boid selbst:** Dann ist er sein eigener Nachbar und zieht sich zu sich selbst; Collision Avoidance teilt durch 0.
- **<code>combine</code> gibt bei langen Wünschen zu viel:** Die Summe der Längen wurde nicht geprüft, bevor der Wunsch dazukam.

#### Eine Sitzung als Journal Club

Die drei Paper unterscheiden sich darin, wie sie ein Verfahren beschreiben: Heckbert mit Pseudocode und Messungen, Perlin mit einer halben Seite und vielen Bildern, Reynolds nur in Worten, aber mit einer langen Begründung aus der Biologie. Fragen dafür: Welches war am leichtesten nachzubauen? Kann man ohne Zahlen prüfen, ob Reynolds recht hat? Er schreibt selbst, die Simulation sei schwer objektiv zu bewerten; wie könnte man es versuchen?
