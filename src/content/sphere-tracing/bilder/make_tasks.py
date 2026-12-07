"""Writes src/content/sphere-tracing/tasks.yaml: the code tasks in JavaScript
with variants in Ruby, Python and Dart, their expected values computed by
stufen/tracing.py. Edit the texts here, then, in the activity's folder:

    python3 bilder/make_tasks.py
"""
import math
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), 'stufen'))
import tracing as T  # noqa: E402

LANGS = ['javascript', 'ruby', 'python', 'dart']
EXT = {'javascript': 'js', 'ruby': 'rb', 'python': 'py', 'dart': 'dart'}
SNAKE = {'softShadow': 'soft_shadow'}
PYFN = {'sphere': T.sphere, 'plane': T.plane, 'torus': T.torus, 'union': T.union, 'intersection': T.intersection,
        'difference': T.difference, 'carved': T.carved, 'trace': T.trace, 'steps': T.steps, 'normal': T.normal,
        'light': T.light, 'blend': T.blend, 'blended': T.blended, 'lava': T.lava, 'softShadow': T.soft_shadow}


class Fn:
    """a scene passed to trace, steps, normal or light"""
    def __init__(self, name):
        self.name = name


def name(n, lang):
    return SNAKE.get(n, n) if lang in ('ruby', 'python') else n


def lit(v, lang):
    if isinstance(v, Fn):
        return f'method(:{v.name})' if lang == 'ruby' else v.name
    if isinstance(v, list):
        return '[' + ', '.join(lit(x, lang) for x in v) + ']'
    return repr(v)


def call(fn, args, lang, kind, digits=3):
    c = f'{name(fn, lang)}(' + ', '.join(lit(a, lang) for a in args) + ')'
    f = 10 ** digits
    if kind == 'none':
        return {'javascript': f'{c} === null', 'ruby': f'{c}.nil?', 'python': f'{c} is None', 'dart': f'{c} == null'}[lang]
    if kind == 'int':
        return c
    if kind == 'list':
        return {'javascript': f'{c}.map((x) => Math.round(x * {f}) / {f} + 0)', 'ruby': f'{c}.map {{ |x| x.round({digits}) + 0.0 }}',
                'python': f'[round(x, {digits}) + 0.0 for x in {c}]', 'dart': f'{c}.map((x) => (x * {f}).round() / {f}).toList()'}[lang]
    bang = '!' if lang == 'dart' and fn == 'trace' else ''
    return {'javascript': f'Math.round({c} * {f}) / {f} + 0', 'ruby': f'({c}).round({digits}) + 0.0',
            'python': f'round({c}, {digits}) + 0.0', 'dart': f'({c}{bang} * {f}).round() / {f}'}[lang]


def expected(fn, args, kind, digits, lang):
    py = [a.name if False else getattr(T, a.name) if isinstance(a, Fn) else a for a in args]
    v = PYFN[fn](*py)
    if kind == 'none':
        assert v is None, (fn, args)
        return 'True' if lang == 'python' else 'true'
    if kind == 'int':
        return str(v)
    if kind == 'list':
        return '[' + ', '.join(repr(round(x, digits) + 0.0) for x in v) + ']'
    return repr(round(v, digits) + 0.0)


def q(s):
    return "'" + s.replace("'", "''") + "'"


def indent(text, n):
    return '\n'.join((' ' * n + line) if line else '' for line in text.strip('\n').split('\n'))


S = 1 / math.sqrt(2)
# (function, arguments, kind, digits): kind is num, int, list or none
CODE = {
    'kugel': [('sphere', [[3.0, 0.0, 0.0], [0.0, 0.0, 0.0], 1.0], 'num', 3),
              ('sphere', [[1.0, 2.0, 3.0], [1.0, 2.0, 1.5], 0.5], 'num', 3),
              ('sphere', [[0.0, 0.2, 0.0], [0.0, 0.0, 0.0], 1.0], 'num', 3)],
    'boden': [('plane', [[1.5, 2.0, -3.0], 0.5], 'num', 3),
              ('plane', [[0.0, -0.25, 4.0], 0.0], 'num', 3)],
    'torus': [('torus', [[2.0, 0.0, 0.0], [0.0, 0.0, 0.0], 1.5, 0.25], 'num', 3),
              ('torus', [[0.0, 1.0, 0.0], [0.0, 0.0, 0.0], 1.5, 0.25], 'num', 3),
              ('torus', [[1.0, 0.3, 2.0], [1.0, 0.3, 0.6], 0.8, 0.3], 'num', 3)],
    'mengen': [('union', [1.5, -0.5], 'num', 3), ('intersection', [1.5, -0.5], 'num', 3),
               ('difference', [1.5, -0.5], 'num', 3), ('difference', [-0.5, -0.2], 'num', 3)],
    'ausgeschnitten': [('carved', [[0.3, 1.2, 0.5]], 'num', 3), ('carved', [[-0.5, 1.0, 1.0]], 'num', 3),
                       ('carved', [[0.0, 0.1, -2.0]], 'num', 3)],
    'strahl': [('trace', [[-1.0, 1.0, -3.0], [0.0, 0.0, 1.0]], 'num', 2),
               ('trace', [[0.0, 1.0, 0.0], [0.0, 1.0, 0.0]], 'none', 0),
               ('trace', [[0.6, 1.4, -3.0], [0.0, 0.0, 1.0], Fn('carved')], 'num', 2)],
    'schritte': [('steps', [[0.0, 1.0, 0.0], [0.0, 1.0, 0.0]], 'int', 0),
                 ('steps', [[-1.0, 1.0, -3.0], [0.0, 0.0, 1.0]], 'int', 0)],
    'normale': [('normal', [[-1 + S, 1 + S, 1.0]], 'list', 3), ('normal', [[3.0, 0.0, -2.0]], 'list', 3),
                ('normal', [[-1.0, 1.0, 0.0]], 'list', 3)],
    'licht': [('light', [[0.0, 0.0, -2.0], [0.0, 1.0, 0.0]], 'num', 3),
              ('light', [[-0.4, 0.0, 1.5], [0.0, 1.0, 0.0]], 'num', 3),
              ('light', [[0.0, 1.0, 1.0], [1.0, 0.0, 0.0]], 'num', 3)],
    'verschmelzen': [('blend', [0.3, 5.0, 0.6, 0.6, 2.0], 'num', 3), ('blend', [0.1, 0.2, 0.6, 0.6, 2.0], 'num', 3),
                     ('blend', [0.0, 0.0, 0.6, 0.6, 2.0], 'num', 3), ('blend', [1.0, 2.0, 0.5, 0.5, 2.0], 'num', 3),
                     ('blend', [0.2, 0.2, 0.5, 0.5, 8.0], 'num', 3)],
    'teilen': [('blended', [[0.3, 0.5, 1.0]], 'num', 3), ('blended', [[-0.2, 2.3, 1.0]], 'num', 3)],
    'lava': [('lava', [[0.2, 1.1, 0.4]], 'num', 3), ('lava', [[0.0, 2.6, 1.0]], 'num', 3), ('lava', [[0.0, 0.1, -3.0]], 'num', 3)],
    'weich': [('softShadow', [[-1.7, 0.001, 1.2], 4.0], 'num', 3), ('softShadow', [[-0.9, 0.001, 2.5], 4.0], 'num', 3)],
}
SAY = {
    ('kugel', 2): 'Innerhalb der Kugel ist der Abstand negativ.',
    ('boden', 1): 'Unter dem Boden ist der Abstand negativ.',
    ('torus', 1): 'Über der Mitte des Lochs: Der nächste Punkt liegt auf dem Ring, nicht in der Mitte.',
    ('mengen', 3): 'Innerhalb von b ist man außerhalb der Differenz: dort ist sie positiv.',
    ('ausgeschnitten', 0): 'Dieser Punkt liegt in der Kugel, aber im ausgeschnittenen Würfel, also außerhalb.',
    ('strahl', 1): 'Nach oben trifft der Strahl nichts.',
    ('strahl', 2): 'Mit einer anderen Szene: `trace` nimmt die Abstandsfunktion, die du ihm gibst.',
    ('schritte', 0): 'Nach oben verdoppelt sich der Abstand zum Boden mit jedem Schritt, bis t größer als FAR ist.',
    ('licht', 1): 'Dieser Punkt des Bodens liegt im Schatten der Kugel.',
    ('licht', 2): 'Die Seite der Kugel, die vom Licht weg zeigt: Der Strahl zum Licht trifft die Kugel selbst.',
    ('verschmelzen', 0): 'Weit weg von b ist der Blend genau der Abstand zu a.',
    ('verschmelzen', 2): 'Wo beide Flächen sich treffen, liegt der Punkt im Blend: negativ.',
    ('verschmelzen', 3): 'Weit weg von beiden sind beide Gewichte 0; dann gilt das Minimum.',
}
FUNC = {'softShadow': 'softShadow'}
PROMPT = {
    'kugel': ('Schreib in `{f}` die Funktion `sphere(p, center, radius)`: den Abstand\n'
              'vom Punkt `p` zur Kugel um `center`, Gleichung (24) aus Anhang A,\n'
              'verschoben. Außen positiv, auf der Fläche 0, innen negativ.'),
    'boden': ('Schreib `plane(p, height)`: den Abstand von `p` zum Boden, der Ebene\n'
              '\\\\(y = \\\\text{{height}}\\\\), Gleichung (23) mit der Normalen nach oben.'),
    'torus': ('Schreib `torus(p, center, big, small)`: den Abstand zu einem Torus, der\n'
              'flach um die y-Achse durch `center` liegt, mit dem großen Radius `big`\n'
              'und dem kleinen `small`, Gleichung (27), nur mit y statt z als Achse.'),
    'mengen': ('Schreib `union(a, b)`, `intersection(a, b)` und `difference(a, b)`, so\n'
               'wie in Abschnitt 2.5: `a` und `b` sind die Abstände zu zwei Körpern, das\n'
               'Ergebnis der Abstand zu ihrer Vereinigung, ihrem Schnitt und zu a ohne b.'),
    'ausgeschnitten': ('Schreib `carved(p)`: den Boden und eine Kugel um `[0, 1, 1]` mit dem\n'
                       'Radius 1, aus der ein Würfel geschnitten ist, `box(p, [0.6, 1.5, 0.4], 0.6)`.\n'
                       'Danach: {run_carved}'),
    'strahl': ('Schreib `trace(origin, direction, distance)` nach Figure 1: Der Strahl\n'
               'beginnt bei `origin` und läuft in Richtung `direction` (Länge 1). Gib\n'
               'das t der ersten Fläche zurück, sobald der Abstand kleiner als\n'
               '`{EPSILON}` ist, oder `{none}`, wenn t `{FAR}` erreicht. Danach: {run_depth}'),
    'schritte': ('Schreib `steps(origin, direction, distance)`: wie `trace`, aber gib die\n'
                 'Zahl der Schritte zurück, bis der Strahl eine Fläche trifft oder `{FAR}`\n'
                 'erreicht. Zähl jeden Wert der Abstandsfunktion, den der Strahl\n'
                 'ausrechnet. Danach: {run_steps}'),
    'normale': ('Schreib `normal(p, distance)` wie Harts Programm (Abschnitt 4.1): aus\n'
                'sechs Werten der Abstandsfunktion, je einem ein kleines Stück `h = 0.0001`\n'
                'vor und hinter `p` in x, y und z. Gib den Vektor mit der Länge 1 zurück.\n'
                'Danach: {run_normals}'),
    'licht': ('Schreib `light(p, n, distance)`: die Helligkeit am Punkt `p` mit der\n'
              'Normalen `n`. Trifft ein Strahl von `p + 0.01 · n` in Richtung `{LIGHT}`\n'
              'eine Fläche, liegt `p` im Schatten: 0.2. Sonst das Skalarprodukt von `n`\n'
              'und `{LIGHT}`, aber nie weniger als 0.2. Danach: {run_light}'),
    'verschmelzen': ('Schreib `blend(fa, fb, ra, rb, p)` nach Anhang D.2: die Gewichte aus\n'
                     'Gleichung (42), dann Gleichung (43). Sind beide Gewichte 0, gib das\n'
                     'Minimum von `fa` und `fb` zurück. Danach: {run_blended}'),
    'teilen': ('Ändere `blended(p)` so, dass der Blend durch die Zahl geteilt wird, die\n'
               'du eben gefunden hast. Danach: {run_blended}'),
    'lava': ('Schreib `lava(p)`: den Boden und eine Kugel um `[0, 1, 1]` mit dem Radius\n'
             '1, zu deren Abstand `0.3 · noise(2 · p)` kommt, geteilt durch die Zahl\n'
             'aus der Aufgabe davor. Danach: {run_lava}'),
    'weich': ('Schreib `{softShadow}(p, k, distance)` nach Quilez: Lauf von `p` zum Licht\n'
              'wie in `trace`, aber beginne bei `t = 0.02` und merk dir das kleinste\n'
              '\\\\(k \\\\cdot d / t\\\\), höchstens 1. Triffst du eine Fläche, gib 0 zurück. Danach:\n'
              '{run_soft}'),
}
HINTS = {
    'kugel': ['''Der Abstand von `p` zum Mittelpunkt ist `length(sub(p, center))`. Wie weit ist
es von dort noch bis zur Fläche?'''],
    'torus': ['''Schau von oben: In x und z ist der Abstand von `q = p - center` zur Mittellinie
des Rings die Länge von `[q.x, q.z]` minus `big`.''',
              '''Mit diesem Wert und `q.y` hast du einen Punkt in einem Querschnitt des
Rings. Sein Abstand zum Kreis mit dem Radius `small` ist die Länge der beiden
minus `small`.'''],
    'mengen': ['''Vereinigung: der nähere der beiden Körper, Gleichung (16). Schnitt: der
fernere, Gleichung (18). Differenz: a geschnitten mit dem Gegenteil von b,
und das Gegenteil von b hat den Abstand `-b`, Gleichung (17).'''],
    'strahl': ['''Beginne mit `t = 0`. Solange `t` kleiner als `{FAR}` ist: der Punkt
`add(origin, scale(direction, t))`, sein Abstand `d`. Ist `d` kleiner als
`{EPSILON}`, ist `t` die Antwort; sonst geht `t` um `d` weiter.'''],
    'normale': ['''In x: der Abstand bei `[p.x + h, p.y, p.z]` minus der bei
`[p.x - h, p.y, p.z]`. Ebenso in y und z. Die drei Unterschiede sind der
Vektor; `normalize` macht ihn 1 lang.'''],
    'licht': ['''Der Strahl zum Licht ist ein `trace`, mit `distance` als Szene. Gibt er ein t
zurück, liegt etwas zwischen `p` und dem Licht.'''],
    'verschmelzen': ['''Gleichung (42): `ga = max(1 - fa / ra, 0)`, ebenso `gb`.''',
                     '''Gleichung (43): der gewichtete Mittelwert der Radien,
`(ga · ra + gb · rb) / (ga + gb)`, mal `1` minus die p-te Wurzel aus
\\\\(\\\\mathit{{ga}}^p + \\\\mathit{{gb}}^p\\\\).'''],
    'lava': ['''Wie `blended`: erst die Kugel mit dem Noise, dann teilen, dann mit dem Boden
vereinigen.'''],
}
RUN = {
    'javascript': 'Wähl in `index.html` »{mode}« und »{scene}«.',
    'ruby': 'Führ `ruby run.rb {mode} {scene}` aus und öffne `result.png`.',
    'python': 'Führ `python3 run.py {mode} {scene}` aus und öffne `result.png`.',
    'dart': 'Führ `dart run run.dart {mode} {scene}` aus und öffne `result.png`.',
}
CONST = {'javascript': ('EPSILON', 'FAR', 'LIGHT', 'null'), 'ruby': ('EPSILON', 'FAR', 'LIGHT', 'nil'),
         'python': ('EPSILON', 'FAR', 'LIGHT', 'None'), 'dart': ('epsilon', 'far', 'lightDirection', 'null')}


def fmt(text, lang):
    kw = {'f': f'spheres/tracing.{EXT[lang]}', 'softShadow': name('softShadow', lang)}
    kw['EPSILON'], kw['FAR'], kw['LIGHT'], kw['none'] = CONST[lang]
    for mode, scene in [('carved', ('light', 'carved')), ('depth', ('depth', 'scene')), ('steps', ('steps', 'scene')),
                        ('normals', ('normals', 'scene')), ('light', ('light', 'scene')), ('blended', ('light', 'blended')),
                        ('lava', ('light', 'lava')), ('soft', ('soft', 'scene'))]:
        kw[f'run_{mode}'] = RUN[lang].format(mode=scene[0], scene=scene[1])
    return text.format(**kw)


def code_task(tid, title, extra=False):
    lines = [f'  - id: {tid}', f'    title: {title}']
    if extra:
        lines.append('    extra: true')
    lines.append('    file: spheres/tracing.js')
    for lang in LANGS:
        pre = '    ' if lang == 'javascript' else '      '
        if lang != 'javascript':
            lines.append(f'    {lang}:')
            lines.append(f'      file: spheres/tracing.{EXT[lang]}')
        lines.append(f'{pre}prompt: |')
        lines.append(indent(fmt(PROMPT[tid], lang), len(pre) + 2))
        hints = HINTS.get(tid)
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
        lines.append(f'{pre}  file: spheres/tracing.{EXT[lang]}')
        lines.append(f'{pre}  cases:')
        for k, (fn, args, kind, digits) in enumerate(CODE[tid]):
            lines.append(f'{pre}    - call: {q(call(fn, args, lang, kind, digits))}')
            lines.append(f'{pre}      expect: {q(expected(fn, args, kind, digits, lang))}')
            if (tid, k) in SAY:
                lines.append(f'{pre}      say: {q(fmt(SAY[(tid, k)], lang))}')
    return '\n'.join(lines) + '\n'


RAW = {}
RAW['vorhersage'] = '''  - id: vorhersage
    title: Wie weit darf er springen?
    prediction: true
    prompt: |
      Ein Strahl soll die erste Fläche finden, auf die er trifft. Du weißt nur,
      wie weit jeder Punkt von der nächsten Fläche entfernt ist, in welcher
      Richtung sie liegt, weißt du nicht. Wie weit darf der Strahl von einem
      Punkt aus weiterspringen, ohne eine Fläche zu überspringen?
    check:
      type: choice
      options:
        - Genau so weit, wie der Abstand an diesem Punkt angibt
        - Immer nur ein kleines festes Stück, sonst könnte er eine dünne Fläche verpassen
        - Höchstens den halben Abstand, um sicher zu sein
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Das geht, aber es ist langsam, und eine Fläche, die dünner ist als das Stück, verpasst er trotzdem.
      - when: { picked: 2 }
        say: Das ist sicher, aber es verschenkt die Hälfte jedes Sprungs.
'''
RAW['ueberblick'] = '''  - id: ueberblick
    title: Was braucht er?
    prompt: |
      Lies den Abstract und »1.2 Overview«. Was braucht Sphere Tracing von einer
      Fläche außer der Funktion selbst?
    check:
      type: choice
      options:
        - Eine Schranke dafür, wie steil die Funktion höchstens ist
        - Die Ableitung der Funktion an jeder Stelle
        - Alle Nullstellen der Funktion entlang des Strahls
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Genau die braucht Hart nicht; die Ableitung darf springen oder fehlen.
      - when: { picked: 2 }
        say: Andere Verfahren suchen alle Nullstellen. Hart findet nur die erste.
'''
RAW['schnitt'] = '''  - id: schnitt
    title: Ist das Maximum genau?
    prompt: |
      Lies Theorem 3 und Figure 4 in Abschnitt 2.5. Ist das Maximum der beiden
      Abstände genau der Abstand zum Schnitt der beiden Körper?
    check:
      type: choice
      options:
        - Nein, nur eine Schranke; der wirkliche Abstand kann größer sein
        - Ja, genau wie das Minimum bei der Vereinigung
        - Nein, das Maximum kann größer sein als der wirkliche Abstand
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Schau dir Fall II in Figure 4 an. Der nächste Punkt von B liegt vielleicht gar nicht im Schnitt.
      - when: { picked: 2 }
        say: Dann dürfte der Strahl nicht so weit springen. Theorem 3 sagt das Gegenteil, mit dem Zeichen ≤.
'''
RAW['arbeit'] = '''  - id: arbeit
    title: Wo braucht er viele Schritte?
    prediction: true
    prompt: |
      Wo im Bild braucht ein Strahl die meisten Schritte, bis er eine Fläche
      trifft oder aufgibt?
    check:
      type: choice
      options:
        - Wo er knapp an einer Fläche vorbeiläuft, an den Rändern der Körper und am Horizont
        - Mitten auf der Kugel, weil sie am nächsten ist
        - Im Himmel, weil er dort bis FAR laufen muss
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Dort ist der Abstand groß, und der Strahl kommt mit wenigen großen Sprüngen an.
      - when: { picked: 2 }
        say: Im Himmel wächst der Abstand zum Boden mit jedem Schritt; dort reichen wenige Sprünge bis FAR.
'''
RAW['steigung'] = '''  - id: steigung
    title: Wie steil ist der Blend?
    prompt: |
      Mit `p = 2` und `ra = rb = r` ist der Blend innen \\\\(r - \\\\sqrt{(r - a)^2 + (r - b)^2}\\\\),
      wobei a und b die beiden Abstände sind. Wie steil kann er höchstens
      werden, wenn a und b selbst höchstens um 1 je Längeneinheit steigen? Gib
      die Zahl auf drei Stellen an.
    hint:
      - |
        Ändert sich der Punkt ein kleines Stück, ändern sich a und b jeweils
        höchstens um dasselbe Stück. Am steilsten wird es, wenn beide
        gleich stark in dieselbe Richtung steigen.
      - |
        Steigen beide um \\\\(s\\\\), wird der Punkt im Kreis um \\\\((r, r)\\\\) diagonal
        verschoben, also um \\\\(\\\\sqrt{s^2 + s^2}\\\\).
    check:
      type: number
      expect: 1.414
      tolerance: 0.005
    feedback:
      - when: { between: [1.99, 2.01] }
        say: Zwei wäre es, wenn sich die Wirkung beider Abstände einfach addierte. Hier liegt sie im Kreis, diagonal.
'''
RAW['lipschitz'] = '''  - id: lipschitz
    title: Wodurch teilen?
    prompt: |
      Die Lava ist der Abstand zur Kugel plus `0.3 · noise(2 · p)`. Die Kugel
      steigt höchstens um 1 je Längeneinheit, Noise um 2,5. Durch welche Zahl
      musst du nach Satz 1 teilen?
    hint:
      - |
        Eine Summe ist höchstens so steil wie ihre Teile zusammen. Wie steil ist
        `0.3 · noise(2 · p)`?
      - |
        `noise(2 · p)` ändert sich doppelt so schnell wie `noise(p)`, also um
        höchstens \\\\(2 \\\\cdot 2{,}5\\\\); mal 0,3 ergibt das 1,5.
    check:
      type: number
      expect: 2.5
      tolerance: 0.005
    feedback:
      - when: { between: [1.74, 1.76] }
        say: Fast. Noise wird bei `2 · p` ausgewertet und ändert sich dort doppelt so schnell.
'''
RAW['shader-strahl'] = '''  - id: shader-strahl
    title: Strahlen auf dem Grafikchip
    prompt: |
      Schreib in `spheres/tracing.frag` die Funktionen `sphere`, `plane`, `torus`
      und `trace` in GLSL, so wie in deinem Programm. `vec3` rechnet selbst mit
      Vektoren: `p - center`, `length(q.xz)`. Die Schleife in `trace` braucht
      eine feste Zahl von Runden: `for (int i = 0; i < 300; i++)`, und sie hört
      mit `break` auf, sobald `t` `FAR` erreicht. Ohne Fläche gibt `trace`
      `-1.0` zurück. Wenn es stimmt, zeigt `tracing.html` die Szene, noch ohne
      Licht.
    file: spheres/tracing.frag
    check:
      type: files
      path: spheres/tracing.frag
      expect:
        format: text
        compile: glsl
        contains:
          - { pattern: '\\blength\\s*\\(\\s*p\\s*-\\s*center\\s*\\)\\s*-\\s*radius\\b', say: 'In `sphere` finde ich `length(p - center) - radius` noch nicht.' }
          - { pattern: '\\bp\\.y\\s*-\\s*height\\b', say: 'In `plane` fehlt noch `p.y - height`.' }
          - { pattern: '\\.xz\\b', say: 'In `torus` fehlt noch der Abstand in x und z, `length(q.xz)`.' }
          - { pattern: '\\bfor\\s*\\(\\s*int\\b', say: '`trace` braucht eine Schleife mit fester Zahl von Runden: `for (int i = 0; i < 300; i++)`.' }
          - { pattern: '\\bt\\s*\\+=\\s*\\w+|\\bt\\s*=\\s*t\\s*\\+', say: 'In `trace` geht `t` noch nicht um den Abstand weiter: `t += d`.' }
          - { pattern: '<\\s*EPSILON\\b', say: 'In `trace` fehlt noch der Vergleich mit `EPSILON`.' }
    feedback:
      - when: { problem: missing }
        say: 'Ich finde `/workspace/spheres/tracing.frag` nicht. Hast du die Dateien in `~/spheres` geholt?'
'''
RAW['shader-licht'] = '''  - id: shader-licht
    title: Licht und Blend auf dem Grafikchip
    prompt: |
      Schreib in `spheres/tracing.frag` noch `blend`, `normal` und `light`, so
      wie in deinem Programm. `scene` lässt die Kugel mit `iTime` in den Torus
      wandern und teilt den Blend durch `sqrt(2.0)`. Wenn es stimmt, verschmilzt
      die Kugel in `tracing.html` mit dem Torus, mit Licht und Schatten; mit der
      Maus drehst du die Szene.
    file: spheres/tracing.frag
    check:
      type: files
      path: spheres/tracing.frag
      expect:
        format: text
        compile: glsl
        contains:
          - { pattern: '\\bpow\\s*\\(', say: '`blend` braucht `pow` für Gleichung (43).' }
          - { pattern: '\\bmax\\s*\\(\\s*1\\.0*\\s*-\\s*fa\\s*/\\s*ra', say: 'Die Gewichte aus Gleichung (42), `max(1.0 - fa / ra, 0.0)`, finde ich noch nicht.' }
          - { pattern: '\\bscene\\s*\\(\\s*p\\s*\\+\\s*vec3\\s*\\(', say: '`normal` rechnet die sechs Werte noch nicht mit `scene(p + vec3(h, 0.0, 0.0))` und so weiter.' }
          - { pattern: '\\btrace\\s*\\(\\s*p\\s*\\+\\s*n\\b', say: '`light` schickt noch keinen Strahl von `p + n * 0.01` zum Licht.' }
          - { pattern: '\\bdot\\s*\\(\\s*n\\s*,\\s*LIGHT\\s*\\)|\\bdot\\s*\\(\\s*LIGHT\\s*,\\s*n\\s*\\)', say: '`light` braucht noch `dot(n, LIGHT)`.' }
    feedback:
      - when: { problem: missing }
        say: 'Ich finde `/workspace/spheres/tracing.frag` nicht. Hast du die Dateien in `~/spheres` geholt?'
'''
RAW['schweigt'] = '''  - id: schweigt
    title: EPSILON und FAR
    prompt: |
      Hart nennt keine Zahlen für ε und D in Figure 1. Probier in deinem
      Programm `EPSILON = 0.1` und `FAR = 8` aus. Was ändert sich im Bild, und
      warum?
    check:
      type: reflection
      min_words: 25
    sentence_starters: ["Mit EPSILON = 0.1", "Mit FAR = 8", "Das liegt daran, dass"]
    examples:
      - |
        Mit EPSILON = 0.1 werden die Körper ein wenig dicker und ihre Ränder
        unscharf, und auch die Schatten werden größer. Mit FAR = 8 hört der
        Boden in einem Bogen auf, dahinter ist Himmel. Das liegt daran, dass
        der Strahl schon 0,1 vor der Fläche aufhört und nach 8 Längeneinheiten
        aufgibt.
      - |
        Mit EPSILON = 0.1 ist das Bild schneller fertig, aber Kanten werden
        rund. Mit FAR = 8 sieht man den Horizont als Kreis um das Auge, wie
        Hart es bei Figure 9 beschreibt. Das liegt daran, dass FAR der Radius
        einer Kugel um das Auge ist, hinter der nichts mehr gezeichnet wird.
'''
RAW['steckbrief'] = '''  - id: steckbrief
    title: Steckbrief
    prompt: |
      Fass das Paper in vier Sätzen zusammen: das Problem, die Idee, das
      Ergebnis und eine Grenze, die du beim Nachbauen gefunden hast.
    check:
      type: reflection
      min_words: 40
    sentence_starters: ["Das Problem war, dass", "Harts Idee ist,", "Dabei kommt heraus, dass", "Eine Grenze ist,"]
    examples:
      - |
        Das Problem war, dass man Flächen, die nur als Funktion gegeben sind,
        mit Strahlen schwer trifft, vor allem mit Knicken und Rauschen. Harts
        Idee ist, immer so weit zu springen, wie der Abstand zur nächsten
        Fläche ist, denn näher kann keine sein. Dabei kommt heraus, dass Kugel,
        Torus, Schnitt, Blend und sogar verbeulte Lava mit derselben kurzen
        Schleife gezeichnet werden. Eine Grenze ist, dass Strahlen knapp an
        Flächen vorbei sehr viele Schritte brauchen.
      - |
        Das Problem war, implizite Flächen ohne Ableitung sicher zu zeichnen.
        Harts Idee ist, nur eine Schranke für die Steigung zu brauchen und durch
        sie zu teilen. Dabei kommt heraus, dass jede Funktion mit bekannter
        Schranke gezeichnet werden kann. Eine Grenze ist, dass der Blend selbst
        keine Schranke ist; ich musste ihn durch √2 teilen.
'''
RAW['eigene'] = '''  - id: eigene
    title: Eine eigene Szene
    extra: true
    prompt: |
      Bau dir eine eigene Szene als neue Funktion, zum Beispiel einen
      Schneemann aus drei Kugeln, einen Würfel mit einem Loch oder einen Ring
      aus Lava. Nimm `union`, `intersection`, `difference` oder `blend`, und
      teil durch eine Schranke, wo es nötig ist. Beschreib, was du gebaut hast
      und wie.
    check:
      type: reflection
      min_words: 20
    sentence_starters: ["Meine Szene zeigt", "Gebaut habe ich sie aus", "Teilen musste ich"]
    examples:
      - |
        Meine Szene zeigt einen Schneemann. Gebaut habe ich sie aus drei Kugeln
        übereinander, verschmolzen mit `blend`, dazu ein Kegel als Nase. Teilen
        musste ich den Blend durch √2.
      - |
        Meine Szene zeigt einen Würfel mit einem runden Loch. Gebaut habe ich
        sie aus `box` und `difference` mit einem langen Zylinder. Teilen musste
        ich nichts, weil Differenz eine Schranke ist.
'''

ORDER = ['vorhersage', 'ueberblick', ('kugel', 'Der Abstand zur Kugel'), ('boden', 'Der Abstand zum Boden'),
         ('torus', 'Der Abstand zum Torus'), ('mengen', 'Vereinigung, Schnitt, Differenz'), 'schnitt',
         ('ausgeschnitten', 'Eine Kugel mit Ecke'), ('strahl', 'Kugeln entlang des Strahls'), 'arbeit',
         ('schritte', 'Wie viele Schritte?'), ('normale', 'Die Normale'), ('licht', 'Licht und Schatten'),
         ('verschmelzen', 'Verschmelzen'), 'steigung', ('teilen', 'Eine Schranke für den Blend'), 'lipschitz', ('lava', 'Lava'),
         'shader-strahl', 'shader-licht', 'schweigt', 'steckbrief', ('weich', 'Weiche Schatten'), 'eigene']
out = ['# Aufgaben zu »Sphere Tracing« (Journal Club 5: Hart 1996).',
       '# Erzeugt von bilder/make_tasks.py; die Texte dort ändern, nicht hier.',
       'format: 1', 'activity: sphere-tracing', 'tasks:']
for item in ORDER:
    if isinstance(item, tuple):
        out.append(code_task(item[0], item[1], extra=item[0] == 'weich'))
    else:
        out.append(RAW[item])
open(os.path.join(os.path.dirname(HERE), 'tasks.yaml'), 'w').write('\n'.join(out))
print('tasks:', len(ORDER))
