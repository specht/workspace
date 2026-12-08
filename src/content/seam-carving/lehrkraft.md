Das achte und letzte Paper des Journal Clubs: Lernende lesen »Seam Carving for Content-Aware Image Resizing« von Shai Avidan und Ariel Shamir (SIGGRAPH 2007) im englischen Original und bauen es nach, in Ruby, Python, Dart oder JS:
- die Energie aus Gleichung (1);
- zwei Strategien aus Figure 2 (ganze Spalten, das billigste Pixel jeder Zeile);
- die billigste Naht mit dynamischer Programmierung und ihr Rückweg;
- schmaler, niedriger, ein Objekt entfernen (Abschnitt 4.6) und breiter (4.3);
- die Index-Karte aus Abschnitt 5 für ein Bild, das sich auf einer Webseite jeder Breite anpasst.

Über das Paper hinaus bauen sie die Vorwärts-Energie aus dem Folgepaper von Rubinstein, Shamir und Avidan (SIGGRAPH 2008), die einen Knick am Fuß des Leuchtturms behebt. Die Seite führt weniger als bei den Papern davor und schickt öfter ins Paper.

<table class='table'>
<tr><th>Ziele</th><td>Die Lernenden können danach<ul>
<li>erklären, warum eine zusammenhängende Naht ein Bild schmaler macht, ohne es zu verzerren oder zu zerreißen, und an Figure 2 begründen, warum einfachere Strategien scheitern,</li>
<li>die billigste Naht mit dynamischer Programmierung finden und den Rückweg aus der Tabelle erklären,</li>
<li>erklären, warum man beim Verbreitern die ersten Nähte in den Spalten des ursprünglichen Bildes braucht und nicht immer wieder die billigste verdoppelt,</li>
<li>an einem Beispiel zeigen, wo ein Verfahren Fehler macht (der Knick im Turm), und erklären, wie ein späteres Paper ihn behebt.</li>
</ul></td></tr>
<tr><th>Voraussetzungen</th><td>Das sechste Paper, <a href='/image-quilting'>Image Quilting</a>: ein Bild als Liste von Zeilen, ein Paper lesen, der billigste Schnitt mit dynamischer Programmierung (<code>cumulative</code> und <code>cut</code>), den die Lernenden hier über das ganze Bild wiederholen. Poisson Image Editing wird nur in »Was die Seite nur erzählt« erwähnt.</td></tr>
<tr><th>Sprache</th><td>Ruby oder Python stellst du auf der <a href='/klasse'>Klassenseite</a> ein, auch Dart oder JS an die erste Stelle. Eine Aufgabe, in einer Sprache gelöst, gilt in jeder.</td></tr>
<tr><th>Ablauf</th><td><ul>
<li><b>1. Doppelstunde:</b> der Fund, das Paper, Einrichten, die Energie, Spalten und Pixel, die billigste Naht, schmaler.</li>
<li><b>2. Doppelstunde:</b> niedriger, der Mast, die ersten Nähte, breiter, die Index-Karte mit <code>multisize.html</code>.</li>
<li><b>3. Doppelstunde:</b> der Knick im Turm, Vorwärts-Energie, am Rand, Steckbrief; für Schnelle die Reihenfolge der Nähte, Gesichter schützen und ein eigenes Foto.</li>
</ul></td></tr>
<tr><th>Dateien</th><td>Alles in <code>/workspace/seam</code>:<ul>
<li><code>seam.rb</code>, <code>.py</code>, <code>.dart</code> oder <code>.js</code>; oben gegeben sind <code>difference</code> (die Unterschiede der drei Kanäle als Beträge zusammengezählt), <code>box</code> für eine rechteckige Maske und <code>REMOVE</code> = −1.000.000;</li>
<li><code>lighthouse.png</code>, 256 mal 200 Pixel;</li>
<li><code>multisize.html</code>, eine Webseite, die das Bild mit der Index-Karte in jeder Breite zeigt;</li>
<li>in Ruby, Python und Dart <code>run.rb</code>, <code>run.py</code> oder <code>run.dart</code>, das <code>result.png</code> schreibt und mit <code>index</code> die Datei <code>index.json</code> (Ruby braucht <code>gem install chunky_png</code>, Dart <code>dart pub get</code>);</li>
<li>in JS <code>index.html</code> und <code>viewer.js</code> mit »Go Live«.</li>
</ul></td></tr>
<tr><th>Prüfung</th><td><ul>
<li>Dreizehn Aufgaben rufen Funktionen aus <code>seam/seam.*</code> im Workspace auf, mit kleinen Bildern aus einer Formel (10 Zeilen, 12 Spalten, oder 6 mal 8) und Tabellen aus ganzen Zahlen. Alle Werte sind ganze Zahlen, die Prüfungen vergleichen genau.</li>
<li>Im Himmel haben viele Pixel dieselbe Energie. Deshalb sagen die Aufgaben, wer bei Gleichstand gewinnt (immer die linke Spalte), und die Prüfungen haben Fälle, die das unterscheiden.</li>
<li>Die Formeln der Testbilder sind gesucht: Ihre Nähte laufen durch die Mitte und schlängeln sich, und Vorwärts-Energie findet dort eine andere Naht als Gleichung (1). Eine Lösung, die immer Spalte 0 nimmt, besteht nicht.</li>
<li>Eine Frage zum Text, vier Vorhersagen und Fragen zum Verständnis, vier Reflexionen, zwei davon für Schnelle (»Ein eigenes Foto« als Zusatz).</li>
</ul></td></tr>
</table>

#### Was das Paper sagt und was die Seite daraus macht

- **Die Energie am Rand:** Gleichung (1) sagt nicht, was in der letzten Spalte und Zeile gilt. Die Dateien nehmen dort den linken Nachbarn und den darüber. Mit 0 hätte der Rand weniger Energie, und Nähte liefen am Rand entlang.
- **Gleichstand:** immer die linke Spalte, bei den Spalten und Pixeln aus Figure 2, beim Ende der Naht in der letzten Zeile und auf dem Rückweg.
- **Ein Objekt entfernen:** Das Paper sagt »low energy«. Die Dateien setzen markierte Pixel auf −1.000.000. Eine Naht ohne markiertes Pixel kostet beim Leuchtturm höchstens 200 · 1530; jede Naht mit markiertem Pixel ist also billiger.
- **Breiter:** Abschnitt 4.3 mittelt die verdoppelte Naht mit ihren Nachbarn links und rechts, Abschnitt 5 behält die Naht und fügt den Mittelwert ein. Die Dateien behalten das Pixel und fügen rechts daneben den abgerundeten Mittelwert mit dem rechten Nachbarn ein; in der letzten Spalte eine Kopie.
- **Die Index-Karte:** Die Dateien rechnen nur die ersten 128 Nähte; alle anderen Pixel bekommen den Index 128. Das Bild geht damit von 128 bis 256 Pixeln Breite. Python braucht dafür gut 3 Sekunden.
- **Vorwärts-Energie:** Rubinstein, Shamir und Avidan geben die drei Kosten an (Abschnitt 5.1). Was in der ersten Zeile gilt, was am Rand gilt und wie der Rückweg geht, sagen sie nicht. Die Dateien entscheiden so:
  - In der ersten Zeile gilt \\(C\_U\\).
  - Ein Pixel außerhalb des Bildes wird durch das Pixel selbst ersetzt.
  - Der Rückweg vergleicht dieselben Summen wie \\(M\\).

  Mit »außerhalb zählt 0« kostet eine Naht am linken Rand nichts, und das Programm frisst das Bild von der Seite her ab, bis in den Turm (ausprobiert). Das fragt die Reflexion »Am Rand«.

#### Die Bilder

- Das Foto ist der Leuchtturm von De Cocksdorp auf Texel (Dietmar Rabich, 2026, CC BY-SA 4.0), links vor dem Funkmast und rechts nach dem Haus beschnitten (<code>bilder/fotos.py</code>).
- Nach 112 Nähten (256 auf 144 Pixel) springt mit Gleichung (1) die linke Kante des Turms unten über den Wolken nach außen; mit Vorwärts-Energie bleibt sie gerade. Bei 80 Nähten auf einem 240 Pixel breiten Foto sah man den Knick noch nicht; darum die 112.
- Der Mast verschwindet nach 8 Nähten. Mit <code>back</code> wird das Bild danach wieder 256 Pixel breit.
- Zeiten (gemessen):
  - <code>narrow</code>: Python 2,8 s, Ruby 3,4 s, Dart 0,5 s.
  - <code>forward</code>: Python 6,4 s, Ruby 6,5 s, Dart 0,3 s.
  - <code>index</code>: Python 3,1 s, Ruby 3,8 s.
- Das Titelbild ist mit Vorwärts-Energie gerechnet (<code>bilder/teaser.py</code>, 330 Nähte aus einem größeren Ausschnitt), mit numpy, nach den Regeln der Lösung; das Skript prüft vorher, dass beide dieselben Nähte finden. Die Bilder auf der Seite stammen aus <code>bilder/ergebnisse.py</code>, die Zeichnungen aus <code>bilder/zeichnungen.py</code>.

#### Was schiefgeht

- **Die Naht springt:** Der Rückweg sucht in der ganzen Zeile darüber das Kleinste statt nur unter den höchstens drei Werten direkt darüber. Dann ist die Naht nicht mehr zusammenhängend, und das Bild zerfällt wie bei <code>pixels</code>.
- **Am Rand abgebrochen:** <code>cumulative</code> oder der Rückweg greift links von Spalte 0 zu; in Python ist <code>M[y][-1]</code> die letzte Spalte, und die Naht springt an den anderen Rand.
- **Der Mast bleibt oder das Bild wird zu schmal:** In <code>remove_object</code> wird die Maske nicht mit dem Bild schmaler; dann passen Maske und Bild nach der ersten Naht nicht mehr zusammen.
- **Breiter, aber mit Streifen:** <code>first_seams</code> gibt die Spalten des schmaleren Bildes zurück statt der ursprünglichen. Dann liegen die verdoppelten Pixel an falschen Orten.
- **Die Index-Karte passt nicht:** <code>multisize.html</code> meldet, dass nicht jede Zeile gleich viele Pixel hat. Meist bekommt ein Pixel zwei Nummern oder keine.

#### Für das Gespräch in der Klasse

- Adobe erwarb von MERL eine Lizenz für Seam Carving, und Avidan wechselte zu Adobe. Wem gehört ein Verfahren, das in einem frei lesbaren Paper steht, und warum kann man es trotzdem lizenzieren?
- Ein Foto, aus dem ein Mast verschwunden ist, sieht echt aus. Wann ist das eine Bildbearbeitung wie jede andere, wann eine Fälschung?
