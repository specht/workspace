"""Writes src/content/boids/tasks.yaml. Edit the texts here, then, in the
activity's folder: python3 bilder/make_tasks.py"""
R = lambda e: f"{e}.map((x) => Math.round(x * 1000) / 1000 + 0)"
F = "[{ pos: [0, 0], vel: [1, 0] }, { pos: [3, 0], vel: [0, 1] }, { pos: [0, 9], vel: [0, 1] }, { pos: [5, 5], vel: [1, 1] }, { pos: [8, 0], vel: [0, 0] }]"
S = lambda e: f"((b) => [b.pos, b.vel].map((v) => v.map((x) => Math.round(x * 1000) / 1000 + 0)))({e})"
def q(s): return "'" + s.replace("'", "''") + "'"
def cases(lst):
    out = []
    for c in lst:
        call, exp = c[0], c[1]
        out.append(f"        - call: {q(call)}\n          expect: {q(exp)}" + (f"\n          say: {q(c[2])}" if len(c) > 2 else ''))
    return '\n'.join(out)
def code(id, title, prompt, cs, hint=None, extra=False):
    h = ''
    if isinstance(hint, list):
        h = '    hint:\n' + '\n'.join('      - |\n' + '\n'.join('        ' + l for l in x.strip().split('\n')) for x in hint) + '\n'
    elif hint:
        h = '    hint: |\n' + '\n'.join('      ' + l for l in hint.strip().split('\n')) + '\n'
    return (f"  - id: {id}\n    title: {title}\n" + ("    extra: true\n" if extra else '') + "    file: boids/boids.js\n    prompt: |\n"
            + '\n'.join('      ' + l for l in prompt.strip().split('\n')) + '\n' + h
            + f"    check:\n      type: javascript\n      file: boids/boids.js\n      cases:\n{cases(cs)}\n")
T = []
T.append('''  - id: vorhersage
    title: Wer führt?
    prediction: true
    prompt: |
      Ein Schwarm aus Tausenden Staren fliegt eine Kurve, und alle drehen
      fast zugleich. Wie machen sie das?
    check:
      type: choice
      options:
        - Jeder Vogel achtet nur auf ein paar Nachbarn in seiner Nähe
        - Ein Vogel an der Spitze führt, und die anderen folgen ihm
        - Jeder Vogel kennt die Mitte des ganzen Schwarms und fliegt dorthin
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Einen Anführer haben Schwärme nicht; wäre es so, müsste die Drehung von vorn nach hinten durch den Schwarm laufen.
      - when: { picked: 2 }
        say: Die Mitte eines Schwarms aus Tausenden sieht kein Vogel; er sieht nur, was um ihn herum ist.
''')
T.append('''  - id: achtzig
    title: Wie viele Vergleiche?
    prompt: |
      Lies »Algorithmic Considerations«. Für 80 Boids rechnete Reynolds 6400
      Vergleiche, für jedes Bild. Wie viele wären es bei 160 Boids?
    check:
      type: number
      expect: 25600
''')
T.append('''  - id: regeln
    title: Drei Regeln, programmierbar
    prompt: |
      Lies »Simulated Flocks«. Reynolds nennt drei Regeln, aber nur in Worten.
      Schreib sie so auf, dass man sie programmieren kann: Was braucht jede
      Regel von den Nachbarn, und in welche Richtung zeigt ihr Wunsch?
    check:
      type: reflection
      min_words: 40
    sentence_starters: ["Collision Avoidance braucht", "Velocity Matching braucht", "Flock Centering braucht"]
    examples:
      - |
        Collision Avoidance braucht die Lage der Nachbarn und zeigt von ihnen
        weg, stärker, je näher sie sind. Velocity Matching braucht ihre
        Geschwindigkeiten und zeigt zum Mittelwert davon. Flock Centering
        braucht ihre Lage und zeigt zu ihrer Mitte.
      - |
        Collision Avoidance braucht für jeden Nachbarn den Vektor von ihm zu
        mir; der Wunsch ist die Summe davon, nah stärker. Velocity Matching
        braucht die Geschwindigkeiten der Nachbarn: Ich will so schnell und in
        dieselbe Richtung wie sie. Flock Centering braucht die Lagen: Ich will
        zur Mitte meiner Nachbarn.
''')
T.append(code('nachbarn', 'Wer ist in der Nähe?', '''
Schreib in `boids/boids.js` die Funktion `neighbors(boid, flock, radius)`:
die anderen Boids aus `flock`, die näher als `radius` an `boid` liegen, in
der Reihenfolge des Schwarms. `boid` selbst gehört nicht dazu.''',
 [(f"const f = {F}; neighbors(f[0], f, 8).map((b) => b.pos)", '[[3, 0], [5, 5]]'),
  (f"const f = {F}; neighbors(f[2], f, 4)", '[]'),
  (f"const f = {F}; neighbors(f[0], f, 8.1).map((b) => b.pos)", '[[3, 0], [5, 5], [8, 0]]', 'Bei einem Radius von 8.1 liegt der Boid bei [8, 0] gerade noch darin; bei 8 nicht, denn er ist nicht näher als 8.')],
 hint='`filter` behält, was eine Bedingung erfüllt. Der Abstand zweier Boids ist `length(sub(other.pos, boid.pos))`; der Boid selbst ist `other === boid`.'))
T.append(code('abstand', 'Collision Avoidance', '''
Schreib `separation(boid, near)`: Jeder Nachbar in `near` schiebt `boid` von
sich weg, mit der Stärke \\\\(1 / d^2\\\\) bei einem Abstand \\\\(d\\\\), so wie
Reynolds nach den Messungen an Fischen gewichtet. Gib die Summe aller Schübe
zurück, ohne Nachbarn `[0, 0]`.''',
 [(R("separation({ pos: [0, 0] }, [{ pos: [2, 0] }])"), '[-0.25, 0]', 'Ein Nachbar im Abstand 2: Er schiebt mit der Stärke 1/4 von sich weg.'),
  (R("separation({ pos: [0, 0] }, [{ pos: [2, 0] }, { pos: [0, 1] }])"), '[-0.25, -1]'),
  (R("separation({ pos: [0, 0] }, [])"), '[0, 0]')],
 hint=['''Die Richtung vom Nachbarn weg ist `sub(boid.pos, other.pos)`. Sie ist `d` lang; wie
lang soll der Schub sein?''', '''Teil den Vektor durch \\\\(d\\\\), dann ist er 1 lang; dann noch durch
\\\\(d^2\\\\). Zusammen: `scale(away, 1 / (d * d * d))`.''']))
T.append(code('gleichschritt', 'Velocity Matching', '''
Schreib `alignment(boid, near)`: der Mittelwert der Geschwindigkeiten der
Nachbarn minus die eigene Geschwindigkeit. Ohne Nachbarn `[0, 0]`.''',
 [(R("alignment({ vel: [1, 0] }, [{ vel: [0, 1] }, { vel: [0, 3] }])"), '[-1, 2]'),
  (R("alignment({ vel: [1, 0] }, [])"), '[0, 0]', 'Ohne Nachbarn gibt es niemanden, an den man sich angleichen könnte.')]))
T.append(code('mitte', 'Flock Centering', '''
Schreib `cohesion(boid, near)`: die Mitte der Nachbarn, der Mittelwert ihrer
Lagen, minus die eigene Lage. Ohne Nachbarn `[0, 0]`.''',
 [(R("cohesion({ pos: [1, 1] }, [{ pos: [3, 1] }, { pos: [1, 5] }])"), '[1, 2]'),
  (R("cohesion({ pos: [1, 1] }, [])"), '[0, 0]')]))
T.append(code('kuerzen', 'Höchstens so lang', '''
Reynolds kürzt jeden Wunsch auf höchstens die Länge 1. Schreib
`truncate(v, max)`: `v` selbst, wenn er höchstens `max` lang ist, sonst ein
Vektor in derselben Richtung mit der Länge `max`.''',
 [(R("truncate([3, 4], 2)"), '[1.2, 1.6]'), (R("truncate([0.3, 0.4], 1)"), '[0.3, 0.4]'),
  (R("truncate([0, 0], 1)"), '[0, 0]', 'Ein Vektor der Länge 0 bleibt, wie er ist; durch 0 teilen geht nicht.')]))
T.append('''  - id: mittel
    title: Warum kein Mittelwert?
    prompt: |
      Lies »Arbitrating Independent Behaviors«. Warum mittelt Reynolds die
      Wünsche der drei Regeln nicht einfach?
    check:
      type: choice
      options:
        - Wünsche in entgegengesetzte Richtungen heben sich auf, und der Boid fliegt geradeaus weiter
        - Ein Mittelwert ist zu langsam zu rechnen
        - Bei einem Mittelwert fliegen die Boids schneller als erlaubt
      correct: 0
''')
T.append(code('verteilen', 'Wünsche der Reihe nach', '''
Schreib `combine(requests, maxAccel)` nach Reynolds' »prioritized
acceleration allocation«: Geh die Wünsche in `requests` der Reihe nach durch
und zähl sie zusammen, solange die Summe ihrer Längen `maxAccel` nicht
überschreitet. Den Wunsch, mit dem sie es täte, kürzt du so, dass die Summe
der Längen genau `maxAccel` ist; danach kommt keiner mehr dazu.''',
 [(R("combine([[0.03, 0], [0, 0.02], [0.01, 0]], 0.04)"), '[0.03, 0.01]', 'Nach dem ersten Wunsch sind 0.03 verbraucht; vom zweiten passt nur noch die Hälfte, der dritte kommt nicht mehr dran.'),
  (R("combine([[0.01, 0], [0, 0.01]], 0.04)"), '[0.01, 0.01]'),
  (R("combine([[0.08, 0], [0, 0.01]], 0.04)"), '[0.04, 0]'),
  (R("combine([[0, 0], [0.05, 0]], 0.04)"), '[0.04, 0]', 'Ein Wunsch der Länge 0 verbraucht nichts; der nächste bekommt alles.')],
 hint=['''Du brauchst zwei Summen: die Beschleunigung selbst, ein Vektor, und die
Summe der Längen, eine Zahl. Reynolds nennt beide »accumulator«.''',
       '''Ist `used + m` größer als `maxAccel`, passt vom Wunsch nur noch
`(maxAccel - used) / m`, mit `scale`. Dann `break`.''']))
T.append(code('schritt', 'Ein Schritt', '''
Schreib `step(boid, accel, maxSpeed, width, height)`: Die neue
Geschwindigkeit ist die alte plus `accel`, gekürzt auf `maxSpeed`; die neue
Lage die alte plus die neue Geschwindigkeit. Wer über einen Rand fliegt,
kommt auf der anderen Seite wieder herein. Gib einen neuen Boid
`{ pos, vel }` zurück; `boid` selbst bleibt, wie er war.''',
 [(S("step({ pos: [10, 10], vel: [0.5, 0] }, [0, 0.2], 1, 160, 90)"), '[[10.5, 10.2], [0.5, 0.2]]'),
  (S("step({ pos: [10, 10], vel: [0.6, 0.8] }, [0.3, 0.4], 1, 160, 90)"), '[[10.6, 10.8], [0.6, 0.8]]', 'Schneller als 1 darf er nicht werden; die Geschwindigkeit wird auf die Länge 1 gekürzt.'),
  (S("step({ pos: [159.8, 5], vel: [0.5, 0] }, [0, 0], 1, 160, 90)"), '[[0.3, 5], [0.5, 0]]', 'Über den rechten Rand hinaus kommt er links wieder herein.'),
  (S("step({ pos: [0.2, 5], vel: [-0.5, 0] }, [0, 0], 1, 160, 90)"), '[[159.7, 5], [-0.5, 0]]', 'Auch über den linken Rand: -0.3 wird 159.7.'),
  ("const b = { pos: [1, 2], vel: [0.5, 0] }; step(b, [0.1, 0], 1, 160, 90); b.pos", '[1, 2]', 'Gib einen neuen Boid zurück; der alte bleibt, wie er war.')],
 hint=['''Erst `vel = truncate(add(boid.vel, accel), maxSpeed)`, dann
`pos = add(boid.pos, vel)`.''', '''`x % width` ist für eine negative Zahl in JavaScript negativ:
`-0.3 % 160` ist `-0.3`. `((x % width) + width) % width` liegt immer zwischen 0 und
`width`.''']))
T.append('''  - id: ohne-abstand
    title: Ohne Collision Avoidance
    prompt: |
      Öffne `index.html` und schieb Collision Avoidance auf 0. Was passiert
      mit dem Schwarm?
    check:
      type: choice
      options:
        - Die Boids drängen sich zusammen, bis viele genau übereinander fliegen
        - Der Schwarm löst sich auf, jeder fliegt für sich
        - Die Boids fliegen alle in verschiedene Richtungen
      correct: 0
''')
T.append('''  - id: ganze-mitte
    title: Die Mitte des ganzen Schwarms
    prompt: |
      Kreuz »Mitte des ganzen Schwarms« an: Flock Centering zieht dann jeden
      Boid zur Mitte aller Boids statt zur Mitte seiner Nachbarn. Was passiert?
    check:
      type: choice
      options:
        - Alle Boids ziehen sich zu einem einzigen Schwarm zusammen, auch die weit entfernten
        - Die Schwärme bleiben, wie sie sind
        - Die Boids verteilen sich gleichmäßig über den Himmel
      correct: 0
''')
T.append('''  - id: rand
    title: Der Rand des Himmels
    prompt: |
      Reynolds' Schwärme fliegen im Raum, und lenken lässt er sie mit Zielen
      und Hindernissen. Dein Himmel hat Ränder. Was passiert bei dir am Rand,
      und welche andere Regel wäre denkbar? Was würde sie am Schwarm ändern?
    check:
      type: reflection
      min_words: 25
    sentence_starters: ["Bei mir kommt ein Boid", "Man könnte auch", "Der Schwarm würde dann"]
    examples:
      - |
        Bei mir kommt ein Boid, der rechts hinausfliegt, links wieder herein.
        Man könnte auch den Rand wie ein Hindernis behandeln, vor dem jeder
        Boid abdreht. Der Schwarm würde dann an den Rändern kehrtmachen und
        bliebe im Bild.
      - |
        Bei mir kommt ein Boid auf der anderen Seite wieder herein, als wäre
        der Himmel ein Ring. Man könnte auch eine vierte Regel nehmen, die zur
        Mitte des Bildes zieht. Der Schwarm würde dann im Kreis fliegen statt
        immer weiter in eine Richtung.
''')
T.append('''  - id: steckbrief
    title: Steckbrief
    prompt: |
      Fass das Paper in vier Sätzen zusammen: das Problem, die Idee, das
      Ergebnis und eine Grenze, die du beim Nachbauen gefunden hast.
    check:
      type: reflection
      min_words: 40
    sentence_starters: ["Das Problem war, dass", "Reynolds' Idee ist,", "Dabei kommt heraus, dass", "Eine Grenze ist,"]
    examples:
      - |
        Das Problem war, dass man die Wege von Hunderten Vögeln in einer
        Animation nicht einzeln vorgeben kann. Reynolds' Idee ist, jeden Vogel
        für sich nach drei Regeln für seine Nachbarn fliegen zu lassen. Dabei
        kommt heraus, dass sich von selbst Schwärme bilden, die sich teilen und
        wieder vereinen. Eine Grenze ist, dass jeder Boid jeden anderen prüft,
        und das wird bei vielen Boids langsam.
      - |
        Das Problem war, Schwärme in Filmen echt aussehen zu lassen. Reynolds'
        Idee ist, keinen Anführer und keine Mitte vorzugeben, sondern nur
        Abstand halten, angleichen und zusammenbleiben. Dabei kommt heraus,
        dass Zuschauer die Bewegung sofort als Schwarm erkennen. Eine Grenze
        ist, dass das Paper keine Zahlen für die Stärken nennt; die musste ich
        selbst ausprobieren.
''')
T.append(code('flucht', 'Ein Raubvogel', '''
Reynolds schreibt, Raubtiere schärften den Schwarmtrieb. Schreib
`flee(boid, predator, radius)`: Ist der Punkt `predator` näher als `radius`,
schiebt er `boid` weg wie ein Nachbar bei Collision Avoidance, mit der Stärke
\\\\(1 / d^2\\\\); sonst `[0, 0]`. Sobald es `flee` gibt, jagt in `index.html` ein
Raubvogel dort, wo die Maus ist; sein Wunsch kommt vor den anderen drei.''',
 [(R("flee({ pos: [0, 0] }, [3, 4], 10)"), '[-0.024, -0.032]'), (R("flee({ pos: [0, 0] }, [30, 40], 10)"), '[0, 0]')], extra=True))
T.append('''  - id: faecher
    title: Fächer statt alle mit allen
    extra: true
    prompt: |
      Reynolds schlägt gegen die \\\\(N^2\\\\) Vergleiche vor, die Boids in
      »bins« zu sortieren, Fächer eines Gitters. Beschreib, wie `neighbors`
      damit schneller würde, und wie groß ein Fach sein sollte.
    check:
      type: reflection
      min_words: 30
    sentence_starters: ["Jeder Boid kommt in das Fach", "Für die Nachbarn muss ich nur", "Ein Fach sollte so groß sein wie"]
    examples:
      - |
        Jeder Boid kommt in das Fach, in dem seine Lage liegt, also bei
        Math.floor(x / size) und Math.floor(y / size). Für die Nachbarn muss
        ich nur das eigene Fach und die acht drumherum ansehen. Ein Fach sollte
        so groß sein wie der Radius der Nachbarschaft, dann liegt kein Nachbar
        weiter weg.
      - |
        Jeder Boid kommt in das Fach seines Gitterplatzes. Für die Nachbarn muss
        ich nur in den Fächern suchen, die der Kreis um den Boid berührt, statt
        im ganzen Schwarm. Ein Fach sollte so groß sein wie der Radius; kleiner
        hieße mehr Fächer prüfen, größer mehr Boids vergleichen.
''')
open('tasks.yaml', 'w').write("# Aufgaben zu »Ein Schwarm aus drei Regeln« (Journal Club 3: Reynolds 1987).\n# Format: docs/aufgaben.md; JavaScript, im Ordner /workspace/boids.\nformat: 1\nactivity: boids\ntasks:\n" + '\n'.join(T))
print(len(T))
