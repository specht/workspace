<div class='meta'>
kind: reference
</div>

<div
    class="autotoc-secondary-trigger"
    data-title="Auf dieser Seite"
    data-levels="h2,h3">
</div>

# Ein Paper lesen

<p class='abstract'>
Ein Paper ist ein wissenschaftlicher Aufsatz: Darin beschreiben Forschende ein neues Verfahren so genau, dass andere es prüfen und nachbauen können. Hier steht, wo Paper erscheinen und wer sie prüft, wie eines aufgebaut ist, wie du es in drei Durchgängen liest, wie du mit Englisch und Formeln zurechtkommst, und wie du ein Paper findest und zitierst.
</p>

## Was ein Paper ist

### Konferenzen und Zeitschriften

In der Informatik erscheinen die meisten wichtigen Paper auf **Konferenzen**: Einmal im Jahr treffen sich die Forschenden eines Gebiets, stellen ihre Arbeiten in Vorträgen vor, und alle angenommenen Paper erscheinen gesammelt in einem Band, den **Proceedings**. Andere Paper erscheinen in **Zeitschriften** (englisch *Journal*), die mehrmals im Jahr herauskommen.

Für Computergrafik ist die wichtigste Konferenz die **SIGGRAPH**, die Konferenz der Fachgruppe für Computergrafik der ACM (Association for Computing Machinery), seit 1974. Ihre Paper erschienen bis 1992 als ein Heft der Zeitschrift *Computer Graphics*, von 1993 bis 2001 in einem eigenen Band und seit 2002 in der Zeitschrift *ACM Transactions on Graphics*. Darum steht unter einem Paper von 1992 »Computer Graphics, 26, 2, July 1992«: Band 26, Heft 2, Juli 1992.

### Peer Review

Bevor ein Paper erscheint, lesen es andere Fachleute und schreiben Gutachten: Ist das Verfahren neu? Stimmen die Ergebnisse? Fehlt etwas Wichtiges? Das heißt **Peer Review** (Begutachtung durch Gleichgestellte). Die Gutachtenden bleiben meist anonym, oft auch die Autorinnen und Autoren. Viele Paper werden abgelehnt: Von den 175 Papern, die 1985 bei der SIGGRAPH eingereicht wurden, erschienen 35.

Ein **Preprint** ist ein Paper vor oder ohne Begutachtung, oft auf [arXiv](https://arxiv.org/) oder auf der Seite der Autoren. Er kann sich von der veröffentlichten Fassung unterscheiden: Wer zitiert, nennt die veröffentlichte.

### Der DOI

Fast jedes Paper hat einen **DOI** (Digital Object Identifier), eine Nummer, die es dauerhaft findet, auch wenn der Verlag seine Seiten umbaut. Vor den DOI gesetzt, wird daraus ein Link: `10.1145/965145.801294` findest du unter `https://doi.org/10.1145/965145.801294`. Das `10.1145` steht für die ACM.

## Wie ein Paper aufgebaut ist

Fast alle Paper haben dieselben Teile, oft unter genau diesen englischen Überschriften:

<div class='scroll-x'><table class='table table-sm reference-table'>
<thead><tr><th>Teil</th><th>Was darin steht</th></tr></thead>
<tbody>
<tr><td>Titel und Autoren</td><td>Worum es geht, wer es geschrieben hat und wo die Autoren damals arbeiteten (eine Universität, eine Firma)</td></tr>
<tr><td><em>Abstract</em></td><td>Das ganze Paper in fünf bis zehn Sätzen: das Problem, die Idee, das Ergebnis</td></tr>
<tr><td><em>Introduction</em></td><td>Warum das Problem wichtig ist, was bisher fehlt, und was dieses Paper beiträgt; oft endet sie mit einer Liste der Beiträge (»Our contributions are …«)</td></tr>
<tr><td><em>Related Work</em></td><td>Auch <em>Background</em>: was andere schon versucht haben und worin sich dieses Paper unterscheidet; hier findest du die Vorgänger</td></tr>
<tr><td><em>Method</em></td><td>Auch <em>Algorithm</em> oder ein eigener Name: das Verfahren selbst, mit Formeln, Pseudocode und Bildern; der Teil, den du nachbaust</td></tr>
<tr><td><em>Results</em></td><td>Auch <em>Evaluation</em>: was herauskommt: Bilder, Messungen, Laufzeiten, Vergleiche mit anderen Verfahren</td></tr>
<tr><td><em>Limitations</em></td><td>Auch <em>Discussion</em>: wo das Verfahren an seine Grenzen kommt; ehrliche Paper sagen es selbst</td></tr>
<tr><td><em>Conclusion</em></td><td>Das Ergebnis noch einmal kurz; unter <em>Future Work</em>, was noch zu tun bleibt</td></tr>
<tr><td><em>References</em></td><td>Alle Arbeiten, auf die sich das Paper stützt, im Text mit einer Nummer wie [5] oder einem Namen wie (Floyd 1976) zitiert</td></tr>
</tbody>
</table>
</div>

Die **Bilder** (englisch *Figures*) tragen in der Computergrafik oft mehr als der Text: Jedes hat eine Unterschrift, die sagt, was man sieht. Ältere Paper sind mit der Schreibmaschine oder frühen Satzprogrammen gesetzt, zweispaltig und eng; die meisten neueren in Mathematik und Informatik sind mit [LaTeX](/reference/latex) gesetzt.

## In drei Durchgängen lesen

Ein Paper liest man nicht von vorn nach hinten. S. Keshav, damals Informatiker an der University of Waterloo, schlug 2007 drei Durchgänge vor, jeder genauer als der davor. Nach jedem kannst du entscheiden, ob sich der nächste lohnt.

<div class='gallery columns-3'>
<figure>
<img class='drawing' src='durchgang-1.svg' alt='Ein Blatt mit zwei Spalten. Hell markiert sind nur Titel, Abstract, die Überschriften, beide Abbildungen, der Schluss und die Literatur; der Fließtext bleibt unmarkiert.'>
<figcaption><strong>Überfliegen:</strong> Titel, Abstract und Einleitung, die Überschriften, die Bilder, der Schluss, ein Blick auf die Literatur.</figcaption>
</figure>
<figure>
<img class='drawing' src='durchgang-2.svg' alt='Dasselbe Blatt, jetzt ist fast alles markiert; nur eine Formel in der linken Spalte ist gestrichelt umrandet statt markiert.'>
<figcaption><strong>Verstehen:</strong> der ganze Text, die Bilder genau; Formeln und Beweise anschauen, aber noch nicht nachrechnen.</figcaption>
</figure>
<figure>
<img class='drawing' src='durchgang-3.svg' alt='Dasselbe Blatt, alles markiert, die Formel kräftig umrandet. Über der unteren rechten Ecke liegt ein kleiner dunkler Editor mit farbigen Zeilen Code.'>
<figcaption><strong>Nachbauen:</strong> jede Formel, jeder Schritt, bis du das Verfahren selbst programmieren kannst.</figcaption>
</figure>
</div>

### Der erste Durchgang: überfliegen

Fünf bis zehn Minuten: Titel, Abstract und Einleitung ganz, dann nur die Überschriften, die Bilder mit ihren Unterschriften und der Schluss. Danach solltest du sagen können, um welches Problem es geht, was die Idee ist und was dabei herauskommt. Keshav nennt fünf Fragen, die du danach beantworten kannst:

1. **Art:** Was für ein Paper ist das: ein neues Verfahren, eine Messung, ein Überblick?
2. **Zusammenhang:** Auf welche anderen Arbeiten baut es auf?
3. **Richtigkeit:** Klingen die Annahmen plausibel?
4. **Beiträge:** Was ist neu daran?
5. **Klarheit:** Ist es gut geschrieben?

### Der zweite Durchgang: verstehen

Bis zu einer Stunde: Jetzt liest du den Text ganz, aber ohne dich an Beweisen oder langen Rechnungen festzubeißen. Schau dir die Bilder und Diagramme genau an: Was ist auf den Achsen? Was wird verglichen? Notiere Begriffe, die du nicht kennst, und Paper aus der Literatur, die du später lesen willst. Danach kannst du jemandem das Paper mit eigenen Worten erklären.

### Der dritte Durchgang: nachbauen

Keshav schreibt, man solle das Paper im dritten Durchgang im Kopf nachbauen: dieselben Annahmen treffen und das Verfahren selbst neu erfinden, dann mit dem Paper vergleichen. Wer programmiert, kann es wirklich nachbauen: Formel für Formel in Code, mit kleinen Beispielen, deren Ergebnis man vorher ausrechnet. Dabei merkst du, was das Paper nicht sagt (was am Rand des Bildes passiert, welche Werte die Konstanten haben) und wo es schwächer ist, als es klingt. Am Anfang dauert das einige Stunden.

<div class='book'>
<i class='bi bi-file-earmark-text'></i>
<p><strong>How to Read a Paper</strong>, S. Keshav, ACM SIGCOMM Computer Communication Review, 2007. Auf zwei Seiten die drei Durchgänge, die fünf Fragen nach dem ersten, und wie man mit derselben Methode einen Überblick über ein ganzes Gebiet bekommt: <a href='https://doi.org/10.1145/1273445.1273458'>frei bei der ACM</a>.</p>
</div>

## Englisch lesen

Fast alle Paper sind englisch. Du musst nicht jedes Wort übersetzen: Lies einen Absatz ganz, bevor du nachschlägst, und schlag nur nach, was du für den Sinn brauchst. Fachbegriffe bleiben oft englisch, auch im Deutschen. Diese Wendungen kommen in fast jedem Paper vor:

<div class='scroll-x'><table class='table table-sm reference-table'>
<thead><tr><th>Englisch</th><th>Bedeutung</th></tr></thead>
<tbody>
<tr><td><em>we propose</em></td><td>wir stellen vor (auch <em>we present</em>, <em>we introduce</em>); hier beginnt der eigene Beitrag</td></tr>
<tr><td><em>novel</em></td><td>neu (beliebt, um den eigenen Beitrag zu betonen)</td></tr>
<tr><td><em>state of the art</em></td><td>der Stand der Technik: das Beste, was es bisher gibt</td></tr>
<tr><td><em>et al.</em></td><td>und andere: »Pérez et al.« steht für ein Paper mit drei oder mehr Autoren</td></tr>
<tr><td><em>i.e.</em>, <em>e.g.</em></td><td>das heißt; zum Beispiel</td></tr>
<tr><td><em>cf.</em></td><td>vergleiche (siehe dort)</td></tr>
<tr><td><em>w.r.t.</em></td><td>bezüglich (<em>with respect to</em>)</td></tr>
<tr><td><em>without loss of generality</em></td><td>ohne Beschränkung der Allgemeinheit: Der Fall steht für alle anderen</td></tr>
<tr><td><em>trivially</em></td><td>offensichtlich (auch <em>it is easy to see</em>); oft eine Stelle, an der man selbst nachrechnen muss</td></tr>
<tr><td><em>we leave … as future work</em></td><td>das haben wir nicht gemacht</td></tr>
</tbody>
</table>
</div>

## Formeln lesen

Ein Zeichen in einer Formel wird fast immer kurz vorher oder direkt danach im Text erklärt (»where \\(d\\) is the distance from the pixel to the line«). Such diese Sätze, bevor du an der Formel verzweifelst. Dann hilft:

- **Laut lesen:** \\(\sum\_{i=1}^{n} w\_i\\) ist »die Summe aller \\(w\_i\\) für \\(i\\) von 1 bis \\(n\\)«, also eine Schleife.
- **Mit Zahlen probieren:** Setz für jedes Zeichen eine kleine Zahl ein und rechne. Was passiert, wenn eine Größe 0 wird oder sehr groß?
- **Die Einheiten prüfen:** Ist das Ergebnis eine Länge, eine Farbe, eine Zahl zwischen 0 und 1?
- **Die Grenzfälle suchen:** Paper sagen oft nicht, was am Rand passiert, etwa bei einer Division durch 0. Genau dort musst du beim Nachbauen selbst entscheiden.

Fett gesetzte Buchstaben (\\(\mathbf{v}\\)) oder solche mit einem Pfeil (\\(\vec{v}\\)) sind meist [Vektoren](/reference/vektoren), ein Index unten (\\(x\_i\\)) nummeriert, ein Index oben kann eine Potenz sein oder auch nur ein Name.

## Ein Paper finden und zitieren

### Finden

- **Mit dem DOI:** `https://doi.org/` und der DOI dahinter führen zur Seite des Verlags.
- **Die [ACM Digital Library](https://dl.acm.org/):** alles, was die ACM veröffentlicht hat, mit SIGGRAPH; seit dem 1. Januar 2026 frei zu lesen.
- **[arXiv](https://arxiv.org/):** Preprints aus Informatik, Mathematik und Physik, frei, seit 1991.
- **[Google Scholar](https://scholar.google.com/):** sucht in fast allen Verlagen. Unter jedem Treffer steht »Zitiert von«: So findest du die Paper, die später darauf aufgebaut haben, und siehst, wie einflussreich es war.
- **Die Seite der Autoren:** Viele stellen ihre Paper selbst als PDF online.

Ein Paper, das nur gegen Geld zu lesen ist, gibt es oft trotzdem frei: als Preprint oder auf der Seite der Autoren. Eine Kopie auf einer beliebigen anderen Seite kann gegen das Urheberrecht verstoßen.

### Zitieren

Wer ein Paper nennt, gibt an: Autoren, Titel, wo und wann es erschienen ist, und den DOI. So etwa:

```text
Paul Heckbert. Color Image Quantization for Frame Buffer Display.
Computer Graphics 16(3), SIGGRAPH ’82, 1982, S. 297–307.
https://doi.org/10.1145/965145.801294
```

Im Text genügt dann der Name mit dem Jahr: »Heckbert (1982) teilt den Farbraum so, dass jede Farbe der Palette gleich viele Pixel vertritt.« Bei drei oder mehr Autoren nennst du den ersten mit »et al.«. Was du wörtlich übernimmst, steht in Anführungszeichen; was du mit eigenen Worten wiedergibst, bekommt trotzdem die Quelle.

## Zum Nachschlagen

- [How to Read a Paper](https://doi.org/10.1145/1273445.1273458), S. Keshav: die drei Durchgänge, ausführlicher
- [ACM Digital Library](https://dl.acm.org/): die Paper der SIGGRAPH und aller Konferenzen der ACM
- [arXiv](https://arxiv.org/): Preprints
- [Google Scholar](https://scholar.google.com/): suchen, und sehen, wer ein Paper zitiert
