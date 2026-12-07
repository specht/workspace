"""Writes src/content/morphing/tasks.yaml: the code tasks in JavaScript with
variants in Ruby, Python and Dart, their expected values computed by
stufen/morph.py. Edit the texts here, then, in the activity's folder:

    python3 bilder/make_tasks.py
"""
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), 'stufen'))
import morph as M  # noqa: E402

EXT = {'javascript': 'js', 'ruby': 'rb', 'python': 'py', 'dart': 'dart'}
SNAKE = {'sourcePoint': 'source_point', 'distanceToLine': 'distance_to_line', 'warpPoint': 'warp_point',
         'interpolateLines': 'interpolate_lines', 'interpolateLinePolar': 'interpolate_line_polar'}
PYFN = {'uv': M.uv, 'sourcePoint': M.source_point, 'distanceToLine': M.distance_to_line, 'weight': M.weight,
        'warpPoint': M.warp_point, 'interpolateLines': M.interpolate_lines, 'blend': M.blend,
        'interpolateLinePolar': M.interpolate_line_polar}


def name(n, lang):
    return SNAKE.get(n, n) if lang in ('ruby', 'python') else n


def lit(v):
    if isinstance(v, list):
        return '[' + ', '.join(lit(x) for x in v) + ']'
    return repr(v)


def rounded(v):
    if isinstance(v, list):
        return [rounded(x) for x in v]
    return round(v, 3) + 0.0


def depth(v):
    return 1 + depth(v[0]) if isinstance(v, list) else 0


def call(fn, args, lang, d):
    c = f'{name(fn, lang)}(' + ', '.join(lit(a) for a in args) + ')'
    if d == 0:
        return {'javascript': f'Math.round({c} * 1000) / 1000 + 0', 'ruby': f'{c}.round(3)',
                'python': f'round({c}, 3)', 'dart': f'({c} * 1000).round() / 1000'}[lang]
    inner = {'javascript': 'Math.round(x * 1000) / 1000 + 0', 'ruby': 'x.round(3)', 'python': 'round(x, 3)',
             'dart': '(x * 1000).round() / 1000'}[lang]
    expr = 'x'
    for _ in range(d):
        if lang == 'javascript':
            expr = f'{expr}.map((x) => {inner})' if expr == 'x' else None
        break
    # build nested maps per language
    if lang == 'javascript':
        f = inner
        for _ in range(d - 1):
            f = f'x.map((x) => {f})'
        return f'{c}.map((x) => {f})'
    if lang == 'ruby':
        f = inner
        for _ in range(d - 1):
            f = f'x.map {{ |x| {f} }}'
        return f'{c}.map {{ |x| {f} }}'
    if lang == 'python':
        f = inner
        for k in range(d - 1):
            f = f'[{f} for x in x]'
        return f'[{f} for x in {c}]'
    f = inner
    for _ in range(d - 1):
        f = f'x.map((x) => {f}).toList()'
    return f'{c}.map((x) => {f}).toList()'


def q(s):
    return "'" + s.replace("'", "''") + "'"


def indent(text, n):
    return '\n'.join((' ' * n + line) if line else '' for line in text.strip('\n').split('\n'))


TWO_D = [[[0, 0], [10, 0]], [[0, 10], [10, 10]]]
TWO_S = [[[2, 0], [12, 0]], [[0, 12], [10, 12]]]
CODE = {
    'uv': [('uv', [[3, 1], [0, 0], [4, 0]]), ('uv', [[2, -2], [0, 0], [4, 0]]), ('uv', [[1, 1], [1, 1], [1, 5]]), ('uv', [[3, 3], [0, 0], [2, 2]])],
    'quellpunkt': [('sourcePoint', [0.75, 1, [0, 0], [0, 8]]), ('sourcePoint', [0.5, 0, [2, 2], [6, 2]]), ('sourcePoint', [1, -1, [1, 1], [1, 5]])],
    'abstand': [('distanceToLine', [[2, -1.5], [0, 0], [4, 0]]), ('distanceToLine', [[5, 3], [0, 0], [4, 0]]), ('distanceToLine', [[-3, 4], [0, 0], [4, 0]])],
    'gewicht': [('weight', [16, 2, 1, 2, 0.5]), ('weight', [16, 0, 1, 2, 0.5]), ('weight', [16, 2, 1, 0, 0.5]), ('weight', [9, 1, 0.5, 2, 0])],
    'viele-linien': [('warpPoint', [[3, 1], [[[0, 0], [4, 0]]], [[[0, 0], [0, 8]]], 1, 2, 0.5]),
                  ('warpPoint', [[3, 4], TWO_D, TWO_D, 1, 2, 0.5]),
                  ('warpPoint', [[5, 5], TWO_D, TWO_S, 1, 2, 0.5]),
                  ('warpPoint', [[5, 1], TWO_D, TWO_S, 1, 2, 0.5])],
    'linien': [('interpolateLines', [[[[0, 0], [4, 0]]], [[[2, 2], [2, 10]]], 0.5]),
               ('interpolateLines', [[[[0, 0], [4, 0]], [[1, 1], [1, 3]]], [[[2, 2], [2, 10]], [[5, 1], [5, 3]]], 0.25]),
               ('interpolateLines', [[[[0, 0], [4, 0]]], [[[2, 2], [2, 10]]], 0])],
    'mischen': [('blend', [[0, 100, 200], [200, 100, 0], 0.25]), ('blend', [[10, 20, 30], [50, 60, 70], 1])],
    'polar': [('interpolateLinePolar', [[[-1, 0], [1, 0]], [[0, -1], [0, 1]], 0.5]), ('interpolateLinePolar', [[[0, 0], [4, 0]], [[0, 0], [8, 0]], 0.5])],
}
SAY = {
    ('uv', 1): 'Unterhalb der Linie ist v negativ: Wo oben und unten ist, entscheidet `perpendicular`.',
    ('uv', 2): 'Genau auf P ist u = 0 und v = 0.',
    ('abstand', 1): 'Hinter Q zählt der Abstand zu Q, nicht zur Verlängerung der Linie.',
    ('abstand', 2): 'Vor P zählt der Abstand zu P.',
    ('gewicht', 2): 'Mit b = 0 hat jede Linie das Gewicht 1, wie weit sie auch weg ist.',
    ('viele-linien', 0): 'Mit einer Linie ist es dasselbe wie `sourcePoint` mit `uv`: eine Drehung und Streckung.',
    ('viele-linien', 1): 'Sind die Linien im Ziel und in der Quelle dieselben, bleibt jeder Punkt, wo er ist.',
    ('linien', 2): 'Bei t = 0 sind es die Linien des ersten Bilds.',
}
PROMPT = {
    'uv': ('Schreib in `{f}` die Funktion `uv(x, p, q)`: die Gleichungen (1) und (2)\n'
           'des Papers. Gib `[u, v]` zurück, u entlang der Linie von `p` nach `q`, v der\n'
           'Abstand von ihr in Pixeln, mit Vorzeichen. `perpendicular` ist schon da.'),
    'quellpunkt': ('Schreib `{sourcePoint}(u, v, p2, q2)`: Gleichung (3), der Punkt, der an\n'
                   'der Linie von `p2` nach `q2` dieselben u und v hat.'),
    'abstand': ('Schreib `{distanceToLine}(x, p, q)`: den kürzesten Abstand von `x` zur\n'
                'Strecke von `p` nach `q`, so wie ihn die Fußnote des Papers beschreibt.'),
    'gewicht': ('Schreib `weight(lineLength, dist, a, b, p)`: Gleichung (4), das Gewicht\n'
                'einer Linie der Länge `lineLength` für ein Pixel im Abstand `dist`.'),
    'viele-linien': ('Schreib `{warpPoint}(x, dst, src, a, b, p)` nach dem Pseudocode für mehrere\n'
                  'Linien: `dst` sind die Linien im Bild, das entsteht, `src` die passenden\n'
                  'Linien im Quellbild, in derselben Reihenfolge. Gib den Punkt X\' zurück,\n'
                  'an dem das Quellbild für das Pixel `x` gelesen wird.'),
    'linien': ('Schreib `{interpolateLines}(lines0, lines1, t)`: die Linien zum Zeitpunkt\n'
               '`t`, so wie die erste Art des Papers sie bewegt: jeden Endpunkt geradlinig\n'
               'von seiner Lage in `lines0` zu der in `lines1`.'),
    'mischen': ('Schreib `blend(c0, c1, t)`: die Farbe zwischen `c0` und `c1`, bei `t = 0`\n'
                'ganz `c0`, bei `t = 1` ganz `c1`. Danach: {run}'),
    'polar': ('Die zweite Art des Papers, Linien zu bewegen: Mitte, Richtung und Länge\n'
              'jede für sich mischen. Schreib `{interpolateLinePolar}(line0, line1, t)` für eine\n'
              'Linie: Die Mitte geht geradlinig, der Winkel (mit `atan2`) und die Länge\n'
              'gleichmäßig. Ersetz im Runner kurz `{interpolateLines}` durch eine Schleife\n'
              'damit und vergleich die Bilder bei `t = 0.5`.'),
}
HINTS = {
    'uv': {'all': ['''Zuerst `d = sub(q, p)`, der Vektor der Linie, und `sub(x, p)`, der Vektor von
P zum Pixel. u ist das Skalarprodukt der beiden, geteilt durch \\\\(|d|^2\\\\).''',
                   '''Für v nimmst du statt `d` den senkrechten Vektor `perpendicular(d)` und
teilst nur einmal durch die Länge, `length(d)`: v ist ein Abstand in Pixeln.''']},
    'quellpunkt': {'all': ['''Geh von `p2` aus u-mal den Vektor `q2 - p2` entlang und dann v Pixel
senkrecht dazu: `perpendicular(d)` hat die Länge von `d`, also teilst du ihn
durch `length(d)`.''']},
    'abstand': {'all': ['''Rechne zuerst u und v mit `uv` aus. Ist u kleiner als 0, liegt das Pixel vor
P, ist u größer als 1, hinter Q; sonst ist der Abstand der Betrag von v.''']},
    'viele-linien': {'all': ['''Für jedes Linienpaar: u und v an der Linie in `dst`, daraus mit
`sourcePoint` der Punkt an der Linie in `src`. Die Verschiebung ist dieser
Punkt minus `x`.''', '''Zähl die Verschiebungen mal ihrem Gewicht zusammen und die Gewichte für
sich. Am Ende ist X' das Pixel `x` plus die Summe der Verschiebungen geteilt
durch die Summe der Gewichte.''']},
}
RUN = {'javascript': 'Öffne `index.html` und schau dir »fade« an.', 'ruby': 'Führ `ruby run.rb fade 0.5` aus und öffne `result.png`.',
       'python': 'Führ `python3 run.py fade 0.5` aus und öffne `result.png`.', 'dart': 'Führ `dart run run.dart fade 0.5` aus und öffne `result.png`.'}


def fmt(text, lang):
    kw = {k: name(k, lang) for k in ['sourcePoint', 'distanceToLine', 'warpPoint', 'interpolateLines', 'interpolateLinePolar']}
    kw['f'] = f'morphing/morph.{EXT[lang]}'
    kw['run'] = RUN[lang]
    return text.format(**kw)


def code_task(tid, title, extra=False):
    lines = [f'  - id: {tid}', f'    title: {title}']
    if extra:
        lines.append('    extra: true')
    lines.append('    file: morphing/morph.js')
    for lang in ['javascript', 'ruby', 'python', 'dart']:
        pre = '    ' if lang == 'javascript' else '      '
        if lang != 'javascript':
            lines.append(f'    {lang}:')
            lines.append(f'      file: morphing/morph.{EXT[lang]}')
        lines.append(f'{pre}prompt: |')
        lines.append(indent(fmt(PROMPT[tid], lang), len(pre) + 2))
        hints = HINTS.get(tid, {}).get('all')
        if hints:
            if len(hints) == 1:
                lines.append(f'{pre}hint: |')
                lines.append(indent(fmt(hints[0], lang), len(pre) + 2))
            else:
                lines.append(f'{pre}hint:')
                for h in hints:
                    lines.append(f'{pre}  - |')
                    lines.append(indent(fmt(h, lang), len(pre) + 4))
        lines.append(f'{pre}check:')
        lines.append(f'{pre}  type: {lang}')
        lines.append(f'{pre}  file: morphing/morph.{EXT[lang]}')
        lines.append(f'{pre}  cases:')
        for k, (fn, args) in enumerate(CODE[tid]):
            value = rounded(PYFN[fn](*args))
            lines.append(f'{pre}    - call: {q(call(fn, args, lang, depth(value)))}')
            lines.append(f'{pre}      expect: {q(lit(value))}')
            if (tid, k) in SAY:
                lines.append(f'{pre}      say: {q(fmt(SAY[(tid, k)], lang))}')
    return '\n'.join(lines) + '\n'


RAW = {}
RAW['vorhersage'] = '''  - id: vorhersage
    title: Nur überblenden
    prediction: true
    prompt: |
      Überblendet man das Foto eines Mädchens Pixel für Pixel in das Foto einer
      alten Frau, was sieht man auf halbem Weg?
    check:
      type: choice
      options:
        - Zwei Gesichter durchscheinend übereinander, mit doppelten Augen und Mündern
        - Ein Gesicht, das halb so alt aussieht wie die Frau
        - Die alte Frau, nur blasser
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Das wäre ein Morph. Beim Überblenden bleibt jedes Pixel, wo es ist; die Augen des Mädchens sitzen an anderen Stellen als die der Frau.
'''
RAW['rueckwaerts'] = '''  - id: rueckwaerts
    title: Vorwärts oder rückwärts?
    prompt: |
      Lies 3.1, »Distortion of a Single Image«. Welche Art rechnen Beier und
      Neely, und warum?
    check:
      type: choice
      options:
        - Rückwärts, für jedes Pixel des neuen Bilds die Stelle im Quellbild, damit jedes Pixel eine Farbe bekommt
        - Vorwärts, jedes Pixel des Quellbilds an seine neue Stelle, damit kein Pixel verloren geht
        - Rückwärts, weil es schneller ist als vorwärts
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Vorwärts bleiben im neuen Bild Löcher, Pixel, auf die nichts fällt; das Paper nennt das als Nachteil.
'''
RAW['rechnungen'] = '''  - id: rechnungen
    title: Wie oft für ein Bild?
    prompt: |
      Lies 3.5, »Performance«. Für ein Bild der Größe 720 × 486 mit 100
      Linienpaaren rechneten Beier und Neely für jedes Pixel jede Linie
      durch. Wie oft war das je Bild?
    check:
      type: number
      expect: 34992000
'''
RAW['nur-warp'] = '''  - id: nur-warp
    title: Nur gewarpt
    prompt: |
      Mach ein Bild mit »warp« bei `t = 1`: das erste Gesicht, gewarpt auf die
      Linien des zweiten. Was siehst du?
    check:
      type: choice
      options:
        - Das Mädchen mit der Form der alten Frau, ihre Augen, ihr Mund und ihr Kinn dort, wo sie bei der Frau sind
        - Die alte Frau
        - Das Mädchen, unverändert
      correct: 0
'''
RAW['gewicht-b'] = '''  - id: gewicht-b
    title: Wenn b null ist
    prediction: true
    prompt: |
      Was passiert mit dem Morph, wenn man in Gleichung (4) b = 0 setzt?
    check:
      type: choice
      options:
        - Jede Linie zählt für jedes Pixel gleich, und alles wird ein Mittel aller Linien
        - Nur die nächste Linie zählt
        - Nichts ändert sich, b ist nur für lange Linien wichtig
      correct: 0
'''
RAW['geister'] = '''  - id: geister
    title: Geister
    prompt: |
      Schau dir den Morph bei `t = 0.5` neben dem Hals an. Beier und Neely
      schreiben, manchmal tauche ein »ghost« eines Teils des Bilds an einer
      Stelle auf, wo er nicht hingehört. Wo siehst du einen, woher kommt er,
      und wie würdest du ihn loswerden?
    check:
      type: reflection
      min_words: 25
    sentence_starters: ["Ich sehe einen Geist", "Er kommt daher, dass", "Loswerden könnte ich ihn,"]
    examples:
      - |
        Ich sehe einen Geist links neben dem Hals, einen blassen Rest vom
        Pferdeschwanz des Mädchens. Er kommt daher, dass die alte Frau dort
        keine Haare hat, nur Hintergrund, und beim Überblenden bleibt die
        Hälfte davon übrig. Loswerden könnte ich ihn, indem ich mit einer Linie
        den Pferdeschwanz hinter den Hals ziehe.
      - |
        Ich sehe einen Geist am Kragen: zwei Säume übereinander. Er kommt daher,
        dass dort keine Linie liegt und die Linien weiter weg den Kragen nicht
        genau an dieselbe Stelle bringen. Loswerden könnte ich ihn, wenn ich
        eine Linie auf den Saum lege.
'''
RAW['shader-linie'] = '''  - id: shader-linie
    title: Eine Linie auf dem Grafikchip
    prompt: |
      Schreib in `morphing/morph.frag` die Funktionen `uv`, `sourcePoint` und
      `distanceToLine` in GLSL, so wie in deinem Programm. `vec2` rechnet
      selbst mit Vektoren: `x - p`, `dot(a, b)`, `length(d)`.
    file: morphing/morph.frag
    check:
      type: files
      path: morphing/morph.frag
      expect:
        format: text
        compile: glsl
        contains:
          - { pattern: '\\bdot\\s*\\(.*\\bperpendicular\\s*\\(', say: 'In `uv` finde ich v noch nicht: das Skalarprodukt mit `perpendicular(d)`.' }
          - { pattern: '/\\s*dot\\s*\\(', say: 'In `uv` wird u noch nicht durch `dot(d, d)` geteilt, das Quadrat der Länge.' }
          - { pattern: '\\bperpendicular\\s*\\([^)]*\\)\\s*/\\s*length\\s*\\(', say: 'In `sourcePoint` fehlt noch der senkrechte Vektor geteilt durch seine Länge.' }
          - { pattern: '\\babs\\s*\\(', say: 'In `distanceToLine` fehlt noch der Betrag von v, `abs`.' }
    feedback:
      - when: { problem: missing }
        say: 'Ich finde `/workspace/morphing/morph.frag` nicht. Hast du die Dateien in `~/morphing` geholt?'
'''
RAW['shader-morph'] = '''  - id: shader-morph
    title: Der Morph auf dem Grafikchip
    prompt: |
      Schreib in `morphing/morph.frag` die Funktion `warpPoint`: die Schleife
      über alle 57 Linienpaare, wie in deinem Programm. Die Linien im Bild, das
      entsteht, sind `mix(linesA[i], linesB[i], t)`, ein `vec4` mit P in `xy`
      und Q in `zw`. Wenn es stimmt, verwandelt `morph.html` die Gesichter
      ineinander, hin und zurück.
    file: morphing/morph.frag
    check:
      type: files
      path: morphing/morph.frag
      expect:
        format: text
        compile: glsl
        contains:
          - { pattern: '\\bfor\\s*\\(\\s*int\\b', say: 'In `warpPoint` fehlt noch die Schleife über die Linien: `for (int i = 0; i < 57; i++)`.' }
          - { pattern: '\\bmix\\s*\\(\\s*linesA\\s*\\[', say: 'Die Linien zum Zeitpunkt t, `mix(linesA[i], linesB[i], t)`, finde ich noch nicht.' }
          - { pattern: '\\bpow\\s*\\(', say: 'Das Gewicht aus Gleichung (4) braucht `pow`.' }
          - { pattern: '/\\s*weightsum\\b', say: 'Am Ende teilst du die Summe der Verschiebungen durch `weightsum`; das finde ich noch nicht.' }
    feedback:
      - when: { problem: missing }
        say: 'Ich finde `/workspace/morphing/morph.frag` nicht. Hast du die Dateien in `~/morphing` geholt?'
'''
RAW['steckbrief'] = '''  - id: steckbrief
    title: Steckbrief
    prompt: |
      Fass das Paper in vier Sätzen zusammen: das Problem, die Idee, das
      Ergebnis und eine Grenze, die du beim Nachbauen gefunden hast.
    check:
      type: reflection
      min_words: 40
    sentence_starters: ["Das Problem war, dass", "Die Idee von Beier und Neely ist,", "Dabei kommt heraus, dass", "Eine Grenze ist,"]
    examples:
      - |
        Das Problem war, dass Überblenden zwei Gesichter nur übereinanderlegt.
        Die Idee von Beier und Neely ist, Linien auf Augen, Nase und Mund in
        beiden Bildern zu legen und jedes Bild so zu warpen, dass die
        Linien aufeinanderliegen, bevor man überblendet. Dabei kommt heraus,
        dass in der Mitte ein Gesicht entsteht, das keines der beiden ist.
        Eine Grenze ist, dass Teile, die nur ein Bild hat, wie Geister
        durchscheinen.
      - |
        Das Problem war, ein Gesicht glaubhaft in ein anderes zu verwandeln.
        Die Idee von Beier und Neely ist, dass jede Linie ihre Umgebung
        mitzieht, je näher, desto stärker. Dabei kommt heraus, dass nur die
        gezogenen Linien genau sitzen und alles dazwischen sich weich anpasst.
        Eine Grenze ist, dass jede Linie für jedes Pixel gerechnet wird, und
        das dauert.
'''

ORDER = ['vorhersage', 'rueckwaerts', ('uv', 'Wo liegt ein Punkt an einer Linie?'), ('quellpunkt', 'Derselbe Punkt an einer anderen Linie'),
         ('abstand', 'Der Abstand zu einer Strecke'), ('gewicht', 'Das Gewicht einer Linie'), ('viele-linien', 'Viele Linien'),
         'rechnungen', ('linien', 'Die Linien dazwischen'), ('mischen', 'Überblenden'), 'nur-warp', 'gewicht-b',
         'shader-linie', 'shader-morph', 'geister', 'steckbrief', ('polar', 'Mitte, Richtung, Länge')]
out = ['# Aufgaben zu »Ein Gesicht wird ein anderes« (Journal Club 4: Beier und Neely 1992).',
       '# Erzeugt von bilder/make_tasks.py; die Texte dort ändern, nicht hier.',
       'format: 1', 'activity: morphing', 'tasks:']
for item in ORDER:
    if isinstance(item, tuple):
        out.append(code_task(item[0], item[1], extra=item[0] == 'polar'))
    else:
        out.append(RAW[item])
open(os.path.join(os.path.dirname(HERE), 'tasks.yaml'), 'w').write('\n'.join(out))
print('tasks:', len(ORDER))
