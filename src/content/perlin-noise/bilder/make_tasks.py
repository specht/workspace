"""Writes src/content/perlin-noise/tasks.yaml: the base tasks in JavaScript,
variants in Ruby, Python and Dart; expected values from cases.json.

    python3 src/content/perlin-noise/bilder/make_tasks.py src/content/perlin-noise/tasks.yaml /tmp/cases.json

After a change, edit the texts here, not in tasks.yaml.
"""
import json, sys

OUT, CASES = sys.argv[1], sys.argv[2]
cases = json.load(open(CASES))
LANGS = ['javascript', 'ruby', 'python', 'dart']
EXT = {'javascript': 'js', 'ruby': 'rb', 'python': 'py', 'dart': 'dart'}
SNAKE = {'boringMarble': 'boring_marble', 'smootherFade': 'smoother_fade'}
CONST = {'javascript': {'MARBLE': 'MARBLE', 'SKY': 'SKY', 'CORONA': 'CORONA'},
         'ruby': {'MARBLE': 'MARBLE', 'SKY': 'SKY', 'CORONA': 'CORONA'},
         'python': {'MARBLE': 'MARBLE', 'SKY': 'SKY', 'CORONA': 'CORONA'},
         'dart': {'MARBLE': 'marbleColors', 'SKY': 'skyColors', 'CORONA': 'coronaColors'}}


def name(n, lang):
    return SNAKE.get(n, n) if lang in ('ruby', 'python') else n


def lit(v):
    if isinstance(v, list):
        return '[' + ', '.join(lit(x) for x in v) + ']'
    if isinstance(v, float) and v == int(v) and abs(v) < 1e9:
        return str(v) if '.' in str(v) else f'{v}'
    return str(v)


def call(fn, args, kind, lang):
    n = name(fn, lang)
    if kind == 'diff':
        a, b = args
        inner = f'{n}({lit(a[0])}, {lit(a[1])}) - {n}({lit(b[0])}, {lit(b[1])})'
        return {'javascript': f'Math.round(({inner}) * 100) / 100 + 0', 'ruby': f'({inner}).round(2)',
                'python': f'round({inner}, 2)', 'dart': f'(({inner}) * 100).round() / 100'}[lang]
    c = f'{n}(' + ', '.join(lit(a) for a in args) + ')'
    if kind == 'num':
        return {'javascript': f'Math.round({c} * 1000) / 1000 + 0', 'ruby': f'{c}.round(3)',
                'python': f'round({c}, 3)', 'dart': f'({c} * 1000).round() / 1000'}[lang]
    return {'javascript': f'{c}.map(Math.round)', 'ruby': f'{c}.map(&:round)',
            'python': f'[round(v) for v in {c}]', 'dart': f'{c}.map((v) => v.round()).toList()'}[lang]


def expect(v):
    if isinstance(v, list):
        return lit(v)
    return lit(float(v))


def q(s):
    return "'" + s.replace("'", "''") + "'"


def indent(text, n):
    return '\n'.join((' ' * n + line) if line else '' for line in text.rstrip('\n').split('\n'))


# per language snippets for prompts and hints
SN = {
    'floor': {'javascript': '`Math.floor(x)`', 'ruby': '`x.floor`', 'python': '`math.floor(x)`', 'dart': '`x.floor()`'},
    'unpack': {'javascript': '`const [a, b, d] = lattice(ix, iy);`', 'ruby': '`a, b, d = lattice(ix, iy)`',
               'python': '`a, b, d = lattice(ix, iy)`', 'dart': '`final g = lattice(ix, iy);` und dann `g[0]`, `g[1]`, `g[2]`'},
    'pow': {'javascript': '`2 ** i`', 'ruby': '`2**i`', 'python': '`2 ** i`', 'dart': '`pow(2, i)` (aus `dart:math`, schon importiert)'},
    'abs': {'javascript': '`Math.abs(…)`', 'ruby': '`(…).abs`', 'python': '`abs(…)`', 'dart': '`(…).abs()`'},
    'sin': {'javascript': '`Math.sin`', 'ruby': '`Math.sin`', 'python': '`math.sin`', 'dart': '`sin` (aus `dart:math`)'},
    'hypot': {'javascript': '`Math.hypot(vx, vy)`', 'ruby': '`Math.hypot(vx, vy)`', 'python': '`math.hypot(vx, vy)`', 'dart': '`sqrt(vx * vx + vy * vy)`'},
    'run': {'javascript': 'Wähl in `index.html` die Textur `{t}`.', 'ruby': 'Führ `ruby run.rb {t}` aus und öffne `result.png`.',
            'python': 'Führ `python3 run.py {t}` aus und öffne `result.png`.', 'dart': 'Führ `dart run run.dart {t}` aus und öffne `result.png`.'},
}


def s(key, lang, **kw):
    return SN[key][lang].format(**kw)


def tex(t, lang):
    return name(t, lang) if t == 'boringMarble' else t


TASKS = [
    dict(id='vorhersage', title='Zufall wie Wolken', prediction=True, raw='''
    prompt: |
      Eine Zufallszahl für jedes Pixel gibt ein Bild wie das Rauschen eines
      alten Fernsehers, kein bisschen wie Wolken. Perlin wollte Zufall, der
      weich aussieht, und jedes Pixel sollte für sich allein gerechnet werden
      können, in beliebiger Reihenfolge. Welcher Weg passt dazu?
    check:
      type: choice
      options:
        - Zufallszahlen auf einem groben Gitter, dazwischen weich gemischt
        - Eine Zufallszahl je Pixel, danach mit den Nachbarpixeln weichgezeichnet
        - Tausend Sinuswellen mit zufälligen Richtungen, zusammengezählt
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Weichzeichnen braucht die Nachbarn eines Pixels; dann lässt sich kein Pixel für sich allein rechnen.
      - when: { picked: 2 }
        say: Das sähe weich aus, aber für jedes Pixel tausend Sinuswellen zu rechnen, war 1985 viel zu langsam.
'''),
    dict(id='eigenschaften', title='Drei Eigenschaften', raw='''
    prompt: |
      Lies den Abschnitt »Noise()«. Wie viele Eigenschaften soll die Funktion
      nach Perlin haben?
    check:
      type: number
      expect: 3
'''),
    dict(id='reihenfolge', title='In welcher Reihenfolge?', raw='''
    prompt: |
      Lies, wie Perlin Noise zwischen den Gitterpunkten ausrechnet. In
      welcher Reihenfolge mischt er?
    check:
      type: choice
      options:
        - Erst entlang x, dann entlang y, dann entlang z
        - Alle acht Ecken eines Würfels auf einmal, nach ihrem Abstand gewichtet
        - Erst entlang z, dann entlang y, dann entlang x
      correct: 0
'''),
    dict(id='geradlinig', title='Erst geradlinig', code='geradlinig', prompt='''
Fang einfach an: Schreib in `{f}` die Funktion `fade(t)` so, dass sie `t`
zurückgibt, geradlinig von 0 nach 1. Die glatte Kurve, die Perlin meint,
kommt später.'''),
    dict(id='lerp', title='Mischen', code='lerp', prompt='''
Schreib die Funktion `lerp(a, b, t)`: bei `t = 0` ist sie `a`, bei `t = 1`
ist sie `b`, dazwischen geht sie gleichmäßig von `a` nach `b`.'''),
    dict(id='corner', title='Die Gleichung eines Gitterpunkts', code='corner', prompt='''
Jeder Gitterpunkt hat bei Perlin eine lineare Gleichung: einen Gradienten
`[a, b]` und einen Wert `d`. `lattice(ix, iy)` gibt sie dir, schon fertig in
`{f}`. Schreib `corner(ix, iy, x, y)`: den Wert dieser Gleichung am
Punkt `(x, y)`. Am Gitterpunkt selbst ist er `d`, und er steigt in Richtung
des Gradienten.''',
         hints=['''Wie weit liegt `(x, y)` vom Gitterpunkt entfernt, in x und in y? Mit diesen
beiden Zahlen und dem Gradienten ist es ein Skalarprodukt.''',
                '''{unpack} gibt dir die drei Zahlen. Der Wert ist
`a * (x - ix) + b * (y - iy) + d`.''']),
    dict(id='gitterpunkt', title='Genau auf dem Gitter', prediction=True, raw='''
    prompt: |
      Was wird `noise(2, 3)` ergeben, genau auf einem Gitterpunkt?
    check:
      type: choice
      options:
        - Den Wert `d` aus `lattice(2, 3)`
        - 0, auf dem Gitter immer
        - Den Mittelwert der vier Ecken der Zelle
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: 0 wäre es, wenn die Gleichungen keinen Wert `d` hätten; bei Perlin 1985 haben sie einen.
'''),
    dict(id='noise', title='Noise', code='noise', prompt='''
Schreib `noise(x, y)`: Such die Zelle des Gitters, in der `(x, y)` liegt,
rechne die Gleichungen ihrer vier Ecken an `(x, y)` aus und misch sie wie
Perlin, erst in x, dann in y, mit `fade` als Gewicht. Danach:
{run}''', run='noise',
         hints=['''Die Ecke unten links ist {floor} und dasselbe für `y`. Die anderen
drei Ecken liegen eins weiter rechts, eins weiter oben, oder beides.''',
                '''`u = fade(x - ix)` und `v = fade(y - iy)` sagen, wie weit es in der
Zelle nach rechts und nach oben geht. Misch erst die beiden unteren Ecken
mit `u`, dann die beiden oberen, dann die beiden Ergebnisse mit `v`.''']),
    dict(id='kariert', title='Was siehst du?', raw='''
    prompt: |
      Schau dir dein Bild von `noise` an, gemischt mit dem geradlinigen
      `fade`. Was fällt auf?
    check:
      type: choice
      options:
        - Gerade helle und dunkle Linien, waagerecht und senkrecht, wie ein Gitter aus Quadraten
        - Weiche Flecken ohne Kanten
        - Ein Rauschen, in dem jedes Pixel anders ist
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Schau genauer hin, am besten aus etwas Abstand. Wo Noise von einer Zelle in die nächste geht, siehst du eine gerade Kante.
      - when: { picked: 2 }
        say: Benachbarte Pixel haben fast dieselbe Farbe; Noise ist an jeder Stelle stetig.
'''),
    dict(id='gleichungssystem', title='Ein Gleichungssystem', raw='''
    prompt: |
      Ein Polynom dritten Grades ist \\\\(f(t) = a t^3 + b t^2 + c t + d\\\\), mit vier
      Unbekannten. Stell für jede der vier Bedingungen eine Gleichung auf und
      löse das Gleichungssystem. Welchen Wert hat a?
    hint:
      - |
        Zwei Bedingungen handeln von Werten: \\\\(f(0) = 0\\\\) und \\\\(f(1) = 1\\\\). Zwei
        handeln von der Steigung, der Ableitung \\\\(f'(t) = 3a t^2 + 2b t + c\\\\):
        \\\\(f'(0) = 0\\\\) und \\\\(f'(1) = 0\\\\).
      - |
        Setz \\\\(t = 0\\\\) ein: Fast alles fällt weg, und es bleiben \\\\(d = 0\\\\) und
        \\\\(c = 0\\\\). Bei \\\\(t = 1\\\\) bleiben zwei Gleichungen für a und b.
      - |
        Es sind \\\\(a + b = 1\\\\) und \\\\(3a + 2b = 0\\\\). Aus der ersten folgt
        \\\\(b = 1 - a\\\\); setz das in die zweite ein.
    check:
      type: number
      expect: -2
    feedback:
      - when: { equals: 2 }
        say: Fast, aber das Vorzeichen stimmt nicht. Setz deine Zahlen in \\\\(3a + 2b = 0\\\\) ein.
      - when: { equals: 3 }
        say: Das ist b. Gefragt ist a, die Zahl vor \\\\(t^3\\\\).
'''),
    dict(id='fade', title='Die glatte Kurve', code='fade', prompt='''
Schreib in `{f}` die Funktion `fade(t)` neu: das Polynom, das du eben
bestimmt hast. Bei `t = 0` ist es 0, bei `t = 1` ist es 1, und an beiden
Enden ist es waagerecht. Danach: {run}''', run='noise',
         hints=['''Setz a und b aus dem Gleichungssystem in \\\\(a t^3 + b t^2\\\\) ein; \\\\(c\\\\) und \\\\(d\\\\) sind 0.''']),
    dict(id='gleich', title='Koeffizienten oder Werte?', raw='''
    prompt: |
      Perlin mischt die Koeffizienten der vier Gleichungen und rechnet die
      gemischte Gleichung dann aus. Du rechnest jede Gleichung aus und mischst
      die Werte. Warum kommt dasselbe heraus?
    check:
      type: reflection
      min_words: 20
    sentence_starters: ["Eine Gleichung auszurechnen heißt", "Darum ist es egal, ob"]
    examples:
      - |
        Eine lineare Gleichung auszurechnen heißt, ihre Koeffizienten mit
        festen Zahlen zu multiplizieren und zusammenzuzählen. Das Mischen ist
        auch nur Multiplizieren und Zusammenzählen. Darum ist es egal, ob man
        zuerst mischt oder zuerst ausrechnet.
      - |
        Der Wert hängt linear von a, b und d ab. Wenn man vier Gleichungen
        mit Gewichten mischt und dann auswertet, bekommt man dieselbe Summe,
        wie wenn man jede auswertet und die Werte mit denselben Gewichten
        mischt.
'''),
    dict(id='fractal', title='Oktaven', code='fractal', prompt='''
Schreib `fractal(x, y, octaves)`: die Summe von
`noise(x * 2^i, y * 2^i) / 2^i` für `i` von 0 bis `octaves - 1`. Danach:
{run}''', run='fractal', hints=['''Eine Schleife über `i`; {pow} ist die Zahl, mit der du `x` und `y`
multiplizierst und durch die du teilst.''']),
    dict(id='turbulence', title='Turbulenz', code='turbulence', prompt='''
Schreib `turbulence(x, y, pixel)` so, wie Perlin es im Anhang zeigt. Wo er
`p / scale` schreibt, teilst du `x` und `y` durch `scale`; `pixelsize` ist
`pixel`. Danach: {run}''', run='turbulence',
         hints=['''Perlins `while`-Schleife beginnt mit `scale = 1` und halbiert es, bis es
nicht mehr größer als `pixel` ist. In jeder Runde kommt der Betrag von
`noise(x / scale, y / scale) * scale` dazu.''', '''Den Betrag gibt {abs}.''']),
    dict(id='knicke', title='Woran erkennst du die Turbulenz?', raw='''
    prompt: |
      Vergleich die Bilder von `fractal` und `turbulence`. Was hat nur die
      Turbulenz?
    check:
      type: choice
      options:
        - Scharfe dunkle Linien, wo Noise durch 0 geht
        - Feinere Einzelheiten, weil sie mehr Oktaven zusammenzählt
        - Eine Richtung, in die alles zu fließen scheint
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Beide zählen Oktaven zusammen; der Unterschied ist der Betrag.
'''),
    dict(id='spline', title='Eine Farbe aus einer Zahl', code='spline', prompt='''
Perlins `marble_color` ist »a spline function mapping scalars to color
vectors«. Schreib `spline(t, colors)`: Die Farben der Liste stehen in
gleichen Abständen zwischen `t = 0` und `t = 1`; dazwischen mischst du die
beiden nächsten mit `lerp`. Was kleiner als 0 ist, zählt wie 0, was größer
als 1 ist, wie 1.''',
         hints=['''Bei drei Farben steht die erste bei `t = 0`, die zweite bei `t = 0.5`, die
dritte bei `t = 1`. Multiplizier `t` mit der Zahl der Abstände; der ganze
Teil sagt, zwischen welchen beiden Farben du bist, der Rest, wie weit.''',
                '''Pass auf `t = 1` auf: Dort gibt es keine Farbe danach. Nimm dann die
beiden letzten Farben und mische ganz zur letzten.''']),
    dict(id='langweilig', title='Langweiliger Marmor', code='langweilig', prompt='''
Schreib `{boringMarble}(x, y)`, Perlins `boring_marble`: die Farbe aus
`spline(0.5 + 0.5 * sin(3 * x), {MARBLE})`. Danach: {run}''', run='boringMarble'),
    dict(id='marmor', title='Marmor', code='marmor', prompt='''
Schreib `marble(x, y, pixel)`: wie `{boringMarble}`, nur mit
`sin(3 * (x + turbulence(x, y, pixel)))`, so wie Perlin die Schichten des
Marmors warpt. Danach: {run}''', run='marble'),
    dict(id='wolken', title='Wolken', code='wolken', prompt='''
Schreib `clouds(x, y, pixel)`: `spline(turbulence(x / 2, y / 2, pixel), {SKY})`.
Danach: {run}''', run='clouds'),
    dict(id='corona', title='Corona', code='corona', prompt='''
Schreib `corona(x, y, pixel)` nach Perlins `corona`: Die Sonne steht bei
`(3, 3)`. Rechne den Abstand `radius` des Punkts von `(3, 3)` aus und nimm
`spline((radius - 1 + turbulence(x - 3, y - 3, pixel)) / 1.8, {CORONA})`.
Danach: {run}''', run='corona', hints=['''Der Abstand ist {hypot} mit `vx = x - 3` und `vy = y - 3`.''']),
    dict(id='drei-d', title='Drei Dimensionen', raw='''
    prompt: |
      Perlins Noise hat drei Dimensionen, deine zwei. Lies »Space Functions
      and Solid Texture«: Was kann Perlin mit drei Dimensionen machen, das mit
      deinen zwei nicht geht?
    check:
      type: reflection
      min_words: 20
    sentence_starters: ["Mit drei Dimensionen kann Perlin", "Mit zwei Dimensionen"]
    examples:
      - |
        Mit drei Dimensionen kann Perlin einen Gegenstand so aussehen lassen,
        als wäre er aus dem Material herausgeschnitzt, etwa die Vase aus
        Marmor. Die Textur muss nicht auf die Oberfläche geklebt werden. Mit
        zwei Dimensionen geht das nur für ein flaches Bild.
      - |
        Mit drei Dimensionen kann Perlin die Farbe an jedem Punkt im Raum
        ausrechnen, an dem eine Oberfläche sichtbar ist. Schneidet man ein
        Stück ab, stimmt das Muster innen weiter. Mit zwei Dimensionen
        müsste man die Textur auf die Form legen.
'''),
    dict(id='shader-noise', title='Noise auf dem Grafikchip', raw='''
    prompt: |
      Schreib in `perlin/noise.frag` die Funktionen `fade`, `corner` und
      `noise` in GLSL, so wie in deinem Programm. `lattice` ist schon da,
      und `mix` ist `lerp`. Wenn es stimmt, zeigt `shader.html` noch keine
      Turbulenz, aber der Shader läuft ohne Fehler.
    file: perlin/noise.frag
    check:
      type: files
      path: perlin/noise.frag
      expect:
        format: text
        compile: glsl
        contains:
          - { pattern: '\\b3\\.0*\\s*-\\s*2\\.0*\\s*\\*\\s*t\\b|\\b3\\.0*\\s*\\*\\s*t\\s*\\*\\s*t\\s*-\\s*2\\.0*', say: 'In `fade` finde ich die Kurve noch nicht, `t * t * (3.0 - 2.0 * t)`; in GLSL mit Punkt.' }
          - { pattern: '\\blattice\\s*\\(\\s*\\w+\\s*\\)', say: '`corner` holt sich die Gleichung des Gitterpunkts noch nicht mit `lattice(i)`.' }
          - { pattern: '\\bfloor\\s*\\(', say: 'In `noise` fehlt noch `floor` für die Ecke unten links.' }
          - { pattern: '\\bcorner\\s*\\(\\s*(?!vec2\\b)\\w', say: '`noise` rechnet die Ecken noch nicht mit `corner` aus.' }
          - { pattern: '\\bfade\\s*\\(\\s*(?!float\\b)\\w', say: '`noise` mischt noch nicht mit `fade`.' }
    feedback:
      - when: { problem: missing }
        say: 'Ich finde `/workspace/perlin/noise.frag` nicht. Hast du die Dateien in `~/perlin` geholt?'
'''),
    dict(id='shader-corona', title='Die Corona bewegt sich', raw='''
    prompt: |
      Schreib in `perlin/noise.frag` die Funktion `turbulence` und lass in
      `mainImage` die Corona wandern, wie Perlins `moving_corona`: Statt
      `dr = 0.0` nimm die Turbulenz an `v - iTime * 0.3 * normalize(v)`.
    file: perlin/noise.frag
    check:
      type: files
      path: perlin/noise.frag
      expect:
        format: text
        compile: glsl
        contains:
          - { pattern: '\\babs\\s*\\(\\s*noise\\s*\\(', say: 'In `turbulence` finde ich den Betrag von `noise` noch nicht: `abs(noise(...))`.' }
          - { pattern: '\\bdr\\s*=\\s*turbulence\\s*\\([^;]*\\biTime\\b', say: '`dr` kommt noch nicht aus `turbulence` mit `iTime`; so wandert die Corona noch nicht.' }
    feedback:
      - when: { problem: missing }
        say: 'Ich finde `/workspace/perlin/noise.frag` nicht. Hast du die Dateien in `~/perlin` geholt?'
'''),
    dict(id='steckbrief', title='Steckbrief', raw='''
    prompt: |
      Fass das Paper in vier Sätzen zusammen: das Problem, die Idee, das
      Ergebnis und eine Grenze, die du beim Nachbauen gefunden hast.
    check:
      type: reflection
      min_words: 40
    sentence_starters: ["Das Problem war, dass", "Perlins Idee ist,", "Dabei kommt heraus, dass", "Eine Grenze ist,"]
    examples:
      - |
        Das Problem war, dass Computerbilder 1985 glatt und künstlich
        aussahen. Perlins Idee ist, Zufall auf einem Gitter weich zu mischen
        und in vielen Größen zusammenzuzählen. Dabei kommt heraus, dass aus
        einer einzigen Funktion Marmor, Wolken und Feuer werden. Eine Grenze
        ist, dass man das Gitter noch sieht, wenn man nur eine Oktave nimmt.
      - |
        Das Problem war, Texturen wie Marmor oder Feuer zu machen, ohne sie zu
        malen. Perlins Idee ist eine Funktion, die überall im Raum weichen
        Zufall gibt und die man mit anderen Funktionen verknüpft. Dabei kommt
        heraus, dass jedes Pixel für sich gerechnet werden kann, sogar auf dem
        Grafikchip. Eine Grenze ist, dass das Paper nicht sagt, welche Kurve
        und welche Zufallszahlen genau gemeint sind.
'''),
    dict(id='glatter', title='Noch glatter', code='glatter', extra=True, prompt='''
2002 ersetzte Perlin in »Improving Noise« seine Kurve durch eine fünften
Grades, die an den Enden auch nicht mehr gekrümmt ist:
\\\\(6t^5 - 15t^4 + 10t^3\\\\). Schreib `{smootherFade}(t)` und vergleich die
Bilder, wenn `noise` sie statt `fade` benutzt.'''),
    dict(id='holz', title='Holz', extra=True, raw='''
    prompt: |
      In der Zusammenfassung nennt Perlin Holz, ein Rezept gibt er nicht.
      Erfinde eins aus `noise`, `turbulence` und `spline`, und beschreib,
      wie es funktioniert.
    check:
      type: reflection
      min_words: 25
    sentence_starters: ["Die Jahresringe entstehen, weil", "Damit sie nicht ganz rund sind,"]
    examples:
      - |
        Die Jahresringe entstehen, weil ich den Abstand zu einem Punkt nehme,
        mit 10 multipliziere und davon nur den Teil nach dem Komma in
        `spline` gebe. Damit sie nicht ganz rund sind, zähle ich vorher
        `turbulence` zum Abstand dazu.
      - |
        Die Jahresringe entstehen, weil ich `sin` vom Abstand zur Mitte
        nehme, wie beim Marmor von x. Damit sie nicht ganz rund sind,
        verschiebe ich den Abstand mit `noise`, und die Farben gehen von hell-
        zu dunkelbraun.
'''),
]


def render_prompt(text, lang, task):
    t = text.strip('\n')
    kw = dict(f=f'perlin/textures.{EXT[lang]}', boringMarble=name('boringMarble', lang), smootherFade=name('smootherFade', lang), **CONST[lang])
    if 'run' in task:
        kw['run'] = s('run', lang, t=tex(task['run'], lang))
    for k in ('unpack', 'floor', 'pow', 'abs', 'hypot'):
        kw[k] = SN[k][lang]
    return t.format(**kw)


def block(task, lang, base):
    key = task['code']
    lines = []
    pre = '    ' if base else '      '
    if not base:
        lines.append(f'    {lang}:')
    lines.append(f'{pre}prompt: |')
    lines.append(indent(render_prompt(task['prompt'], lang, task), len(pre) + 2))
    if task.get('hints') and len(task['hints']) == 1:
        lines.append(f'{pre}hint: |')
        lines.append(indent(render_prompt(task['hints'][0], lang, task), len(pre) + 2))
    elif task.get('hints'):
        lines.append(f'{pre}hint:')
        for h in task['hints']:
            lines.append(f'{pre}  - |')
            lines.append(indent(render_prompt(h, lang, task), len(pre) + 4))
    lines.append(f'{pre}check:')
    lines.append(f'{pre}  type: {lang}')
    lines.append(f'{pre}  file: perlin/textures.{EXT[lang]}')
    lines.append(f'{pre}  cases:')
    for fn, args, kind, v in cases[key]:
        lines.append(f'{pre}    - call: {q(call(fn, args, kind, lang))}')
        lines.append(f'{pre}      expect: {q(expect(v))}')
    return '\n'.join(lines)


out = ['# Aufgaben zu »Perlin Noise« (Journal Club 2: Perlin 1985).',
       '# Format: docs/aufgaben.md; die Aufgaben in JavaScript, darunter die Fassungen',
       '# in Ruby, Python und Dart. Erzeugt aus den Rechnungen von stufen/textures.py.',
       'format: 1', 'activity: perlin-noise', 'tasks:']
for task in TASKS:
    out.append(f'  - id: {task["id"]}')
    out.append(f'    title: {task["title"]}')
    if task.get('prediction'):
        out.append('    prediction: true')
    if task.get('extra'):
        out.append('    extra: true')
    if 'raw' in task:
        out.append(task['raw'].strip('\n'))
    else:
        out.append(f'    file: perlin/textures.js')
        out.append(block(task, 'javascript', True))
        for lang in ['ruby', 'python', 'dart']:
            out.append(block(task, lang, False).replace(f'    {lang}:\n', f'    {lang}:\n      file: perlin/textures.{EXT[lang]}\n', 1))
    out.append('')
open(OUT, 'w').write('\n'.join(out))
print('tasks:', len(TASKS))
