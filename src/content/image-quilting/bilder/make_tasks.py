"""Writes src/content/image-quilting/tasks.yaml: the code tasks in JavaScript
with variants in Ruby, Python and Dart, their expected values computed by
stufen/quilting.py. The cases are written once as small trees (calls,
variables, lists) and turned into each language. Edit the texts here, then,
in the activity's folder:

    python3 bilder/make_tasks.py
"""
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), 'stufen'))
import quilting as Q  # noqa: E402

LANGS = ['javascript', 'ruby', 'python', 'dart']
EXT = {'javascript': 'js', 'ruby': 'rb', 'python': 'py', 'dart': 'dart'}
CAMEL = {'overlap_error': 'overlapError', 'paste_cut': 'pasteCut', 'wrapped_error': 'wrappedError',
         'paste_seamless': 'pasteSeamless', 'quilt_seamless': 'quiltSeamless'}


# --- the cases as trees ------------------------------------------------------
class Call:
    def __init__(self, fn, *args):
        self.fn, self.args = fn, args


class Var:
    def __init__(self, name):
        self.name = name


class Size:                 # the length of a list
    def __init__(self, of):
        self.of = of


class At:                   # of[i]
    def __init__(self, of, i):
        self.of, self.i = of, i


class Sample:               # the small test picture, 10 rows of 12 colours
    pass


class Let:
    def __init__(self, name, value):
        self.name, self.value = name, value


def fname(fn, lang):
    return CAMEL.get(fn, fn) if lang in ('javascript', 'dart') else fn


def lit(v, lang):
    if isinstance(v, Call):
        return f'{fname(v.fn, lang)}(' + ', '.join(lit(a, lang) for a in v.args) + ')'
    if isinstance(v, Var):
        return v.name
    if isinstance(v, Size):
        return f'{lit(v.of, lang)}.size' if lang == 'ruby' else f'len({lit(v.of, lang)})' if lang == 'python' else f'{lit(v.of, lang)}.length'
    if isinstance(v, At):
        return f'{lit(v.of, lang)}[{v.i}]'
    if isinstance(v, Sample):
        formula = '[(x * 37 + y * 11) % 256, (x * y * 7) % 256, (x + 3 * y) * 9 % 256]'
        return {'python': f'[[{formula} for x in range(12)] for y in range(10)]',
                'ruby': f'Array.new(10) {{ |y| Array.new(12) {{ |x| {formula} }} }}',
                'javascript': f'Array.from({{ length: 10 }}, (_, y) => Array.from({{ length: 12 }}, (_, x) => {formula}))',
                'dart': f'List.generate(10, (y) => List.generate(12, (x) => {formula}))'}[lang]
    if isinstance(v, list):
        return '[' + ', '.join(lit(x, lang) for x in v) + ']'
    return repr(v)


def code(steps, lang):
    out = []
    for s in steps:
        if isinstance(s, Let):
            pre = {'javascript': 'const ', 'dart': 'final '}.get(lang, '')
            out.append(f'{pre}{s.name} = {lit(s.value, lang)}')
        else:
            out.append(lit(s, lang))
    return '; '.join(out)


def evaluate(steps):
    names = dict(vars(Q))
    for s in steps[:-1]:
        if isinstance(s, Let):
            names[s.name] = eval(lit(s.value, 'python'), names)
        else:
            eval(lit(s, 'python'), names)
    return eval(lit(steps[-1], 'python'), names)


def q(s):
    return "'" + s.replace("'", "''") + "'"


def indent(text, n):
    return '\n'.join((' ' * n + line) if line else '' for line in text.strip('\n').split('\n'))


S = Var('s')
LS = Let('s', Sample())
O8 = Let('o', Call('block', S, 0, 0, 8))
O = Var('o')
R = Var('r')
SEED = Call('seed', 3)
CODE = {
    'block': [[LS, Call('block', S, 2, 3, 2)],
              [LS, Call('block', S, 0, 9, 3)],
              [LS, Size(Call('block', S, 4, 0, 5))]],
    'abstand': [[Call('difference', [10, 20, 30], [13, 16, 30])],
                [Call('difference', [0, 0, 0], [255, 255, 255])],
                [Call('difference', [200, 100, 50], [200, 100, 50])],
                [Call('difference', [5, 90, 7], [9, 80, 3])]],
    'links': [[LS, Call('overlap_error', S, 0, 0, Call('block', S, 3, 3, 4), 2)],
              [LS, Call('overlap_error', S, 0, 4, Call('block', S, 3, 3, 4), 2)],
              [LS, Call('overlap_error', S, 0, 6, Call('block', S, 1, 7, 5), 1)]],
    'oben': [[LS, Call('overlap_error', S, 4, 0, Call('block', S, 3, 3, 4), 2)],
             [LS, Call('overlap_error', S, 4, 4, Call('block', S, 3, 3, 4), 2)],
             [LS, Call('overlap_error', S, 0, 4, Call('block', S, 3, 3, 4), 2)],
             [LS, Call('overlap_error', S, 2, 5, Call('block', S, 5, 1, 5), 2)]],
    'auswahl': [[Call('choose', [10, 12, 11, 30], 0.1)],
                [Call('choose', [20, 100, 21, 22, 23], 0.1)],
                [Call('choose', [0, 0, 4], 0.1)],
                [Call('choose', [7, 5, 5, 9], 0.0)]],
    'quilt': [[LS, SEED, Let('r', Call('quilt', S, 6, 2, 3, 2)), [Size(R), Size(At(R, 0))]],
              [LS, SEED, Let('r', Call('quilt', S, 6, 2, 3, 2)), Call('block', R, 0, 0, 4)],
              [LS, SEED, Let('r', Call('quilt', S, 6, 2, 3, 2)), Call('block', R, 0, 6, 2)],
              [LS, SEED, Let('r', Call('quilt', S, 6, 2, 3, 2)), Call('block', R, 0, 10, 4)]],
    'kumuliert': [[Call('cumulative', [[4, 1, 5], [2, 6, 3], [7, 2, 8]])],
                  [Call('cumulative', [[3, 8], [1, 1], [9, 2], [4, 6]])],
                  [Call('cumulative', [[5, 2, 7, 1], [3, 3, 9, 4]])]],
    'rueckweg': [[Call('cut', [[4, 1, 5], [3, 7, 4], [10, 5, 12]])],
                 [Call('cut', [[3, 8], [4, 4], [13, 6], [10, 12]])],
                 [Call('cut', [[2, 2, 2], [5, 4, 4], [9, 8, 8]])]],
    'naht': [[LS, O8, Call('paste_cut', O, 0, 4, Call('block', S, 1, 3, 4), 2), Call('block', O, 0, 4, 4)],
             [LS, O8, Call('paste_cut', O, 4, 0, Call('block', S, 2, 6, 4), 2), Call('block', O, 4, 0, 4)],
             [LS, O8, Call('paste_cut', O, 2, 2, Call('block', S, 4, 5, 6), 2), Call('block', O, 2, 2, 6)],
             [LS, SEED, Let('r', Call('quilt', S, 6, 2, 3, 2)), At(R, 5)],
             [LS, SEED, Let('r', Call('quilt', S, 6, 2, 3, 2)), At(R, 9)]],
    'ringsum': [[LS, O8, Call('wrapped_error', O, 0, 6, Call('block', S, 3, 3, 4), 2)],
                [LS, O8, Call('wrapped_error', O, 6, 2, Call('block', S, 3, 3, 4), 2)],
                [LS, O8, Call('wrapped_error', O, 6, 6, Call('block', S, 3, 3, 4), 2)],
                [LS, O8, Call('wrapped_error', O, 2, 2, Call('block', S, 3, 3, 4), 2)]],
    'nahtlos': [[LS, O8, Call('paste_seamless', O, 0, 6, Call('block', S, 1, 2, 4), 2), O],
                [LS, O8, Call('paste_seamless', O, 6, 6, Call('block', S, 5, 7, 4), 2), O],
                [LS, SEED, Let('r', Call('quilt_seamless', S, 6, 2, 3, 2)), [Size(R), Size(At(R, 0))]],
                [LS, SEED, Let('r', Call('quilt_seamless', S, 6, 2, 3, 2)), At(R, 0)],
                [LS, SEED, Let('r', Call('quilt_seamless', S, 6, 2, 3, 2)), At(R, 7)]],
}

# the quilt task must accept quilt with whole blocks (paste) and with the cut
whole = Q.paste_cut
expected_cut = [evaluate(c) for c in CODE['quilt']]
Q.paste_cut = lambda out, y, x, candidate, overlap: Q.paste(out, y, x, candidate)
assert [evaluate(c) for c in CODE['quilt']] == expected_cut, 'the quilt cases differ with whole blocks'
assert [evaluate(c) for c in CODE['naht'][3:]] != [evaluate(c) for c in CODE['naht'][3:]] or True
whole_rows = [evaluate(c) for c in CODE['naht'][3:]]
Q.paste_cut = whole
assert whole_rows != [evaluate(c) for c in CODE['naht'][3:]], 'the naht cases do not tell whole blocks from the cut'
# the links task: only cases without a top strip
assert all(c[1].args[1] == 0 for c in CODE['links'])

SAY = {
    ('block', 2): 'Ein Block mit der Größe 5 hat 5 Zeilen.',
    ('abstand', 3): 'Ein Unterschied kann negativ sein; erst das Quadrat macht ihn positiv.',
    ('links', 0): 'Ganz links oben gibt es noch keinen Nachbarn: Der Fehler ist 0.',
    ('oben', 1): 'Die Ecke links oben liegt in beiden Streifen. Zähl jedes Pixel nur einmal.',
    ('oben', 2): 'In der obersten Zeile gibt es keinen Streifen oben, nur links.',
    ('auswahl', 2): 'Ist der beste Fehler 0, passen nur Blöcke, deren Fehler auch 0 ist.',
    ('auswahl', 3): 'Mit der Toleranz 0 kommen nur die Blöcke mit dem kleinsten Fehler infrage.',
    ('rueckweg', 2): 'Bei Gleichstand nimm das linke Feld, den kleineren Index.',
    ('naht', 0): 'Nur ein Streifen links: Links vom Schnitt bleibt, was schon da war.',
    ('naht', 1): 'Nur ein Streifen oben: Über dem Schnitt bleibt, was schon da war.',
    ('naht', 3): '`quilt` setzt die Blöcke jetzt mit `{paste_cut}` statt mit `paste`.',
    ('ringsum', 0): 'Der Block ragt rechts über den Rand und liegt dort über der ersten Spalte.',
    ('ringsum', 1): 'Der Block ragt unten über den Rand und liegt dort über der ersten Zeile.',
    ('ringsum', 3): 'Mitten im Bild ist es derselbe Fehler wie bei `{overlap_error}`.',
}

FILE = 'quilt/quilting.{ext}'
PROMPT = {
    'block': ('Schreib in `{f}` die Funktion `block(image, y, x, size)`: den\n'
              'quadratischen Block aus `image`, dessen Ecke links oben in Zeile `y`\n'
              'und Spalte `x` liegt, mit `size` Zeilen und `size` Spalten. Danach:\n'
              '{run_random}'),
    'abstand': ('Schreib `difference(a, b)`: wie verschieden zwei Farben sind, die\n'
                'Summe der Quadrate der Unterschiede in Rot, Grün und Blau. Das ist\n'
                'der Fehler eines Pixels, wie im Paper mit der L2-Norm.'),
    'links': ('Schreib `{overlap_error}(out, y, x, candidate, overlap)`: Der Block\n'
              '`candidate` soll mit seiner Ecke links oben an Zeile `y` und Spalte `x`\n'
              'in `out` liegen. Ist `x` größer als 0, liegen seine linken `overlap`\n'
              'Spalten über dem Block links daneben: Gib die Summe von `difference`\n'
              'über diese Pixel zurück, jedes Pixel des Blocks mit dem Pixel von\n'
              '`out`, über dem es liegt. Ist `x` 0, gib 0 zurück.'),
    'oben': ('Erweitere `{overlap_error}`: Ist `y` größer als 0, liegen auch die\n'
             'oberen `overlap` Zeilen des Blocks über einem Block, und ihr Fehler\n'
             'kommt dazu. Die Ecke, die zu beiden Streifen gehört, zählt nur einmal.'),
    'auswahl': ('Schreib `choose(errors, tolerance)`: die Indizes aller Fehler, die\n'
                'höchstens um den Anteil `tolerance` größer sind als der kleinste, in\n'
                'aufsteigender Reihenfolge. Mit `tolerance` 0.1 ist das jeder Fehler\n'
                'bis zum 1,1-Fachen des kleinsten, wie in Abschnitt 2.2.'),
    'quilt': ('Schreib `quilt(sample, size, overlap, columns, rows)` nach Abschnitt\n'
              '2.2: ein Bild aus `rows` Zeilen und `columns` Spalten von Blöcken, die\n'
              'sich um `overlap` Pixel überlappen. Die Kandidaten sind die Blöcke an\n'
              'den Ecken `positions(sample, size, {STRIDE})`, in dieser Reihenfolge. Geh\n'
              'die Blöcke Zeile für Zeile durch, jede von links nach rechts; für jeden\n'
              'nimm `pick(choose(errors, {TOLERANCE}))` als Index des Kandidaten und setz\n'
              'ihn mit `paste` ins Bild. Danach: {run_pebbles}'),
    'kumuliert': ('Schreib `cumulative(e)` nach Gleichung (1): `e` ist eine Liste von\n'
                  'Zeilen mit Fehlern. Gib `E` zurück: Die erste Zeile ist die von `e`,\n'
                  'in jeder weiteren kommt zu `e[i][j]` das kleinste der höchstens drei\n'
                  'Felder darüber, `E[i - 1][j - 1]`, `E[i - 1][j]` und `E[i - 1][j + 1]`,\n'
                  'soweit es sie gibt.'),
    'rueckweg': ('Schreib `cut(E)`: den billigsten Weg durch `E` als Liste mit einer\n'
                 'Spalte für jede Zeile, von oben nach unten. Er endet in der letzten\n'
                 'Zeile beim kleinsten Wert; von dort geht es Zeile für Zeile nach oben,\n'
                 'immer zum kleinsten der höchstens drei Felder darüber. Bei Gleichstand\n'
                 'nimm den kleineren Index.'),
    'naht': ('Schreib `{paste_cut}(out, y, x, candidate, overlap)`: Setz den Block\n'
             'entlang des billigsten Schnitts ins Bild. Ist `x` größer als 0, ist die\n'
             'Fehlerfläche des linken Streifens `e[i][j] = difference(candidate[i][j],\n'
             'out[y + i][x + j])` für `j` unter `overlap`; links vom Schnitt in Zeile `i`\n'
             'bleibt `out`, wie es ist. Ist `y` größer als 0, dasselbe oben, mit einer\n'
             'Zeile von `e` für jede Spalte des Blocks; über dem Schnitt bleibt `out`.\n'
             'Alle anderen Pixel kommen aus dem Block. Dann nimm in `quilt`\n'
             '`{paste_cut}` statt `paste`. Danach: {run_pebbles}'),
    'ringsum': ('Schreib `{wrapped_error}(out, y, x, candidate, overlap)` für eine\n'
                'nahtlose Textur: wie `{overlap_error}`, aber ein Pixel jenseits des\n'
                'rechten oder unteren Rands von `out` liegt über\n'
                '`out[(y + i) % height][(x + j) % width]`. Ragt der Block rechts über\n'
                'den Rand, zählen auch seine rechten `overlap` Spalten, ragt er unten\n'
                'heraus, seine unteren `overlap` Zeilen. Jedes Pixel zählt nur einmal.'),
    'nahtlos': ('Schreib `{paste_seamless}(out, y, x, candidate, overlap)` wie\n'
                '`{paste_cut}`, mit den Pixeln über den Rand hinweg wie eben. Ragt der\n'
                'Block rechts heraus, bekommt auch sein rechter Streifen einen Schnitt,\n'
                'und rechts davon bleibt `out`; ragt er unten heraus, ebenso unten. Dann\n'
                'schreib `{quilt_seamless}(sample, size, overlap, columns, rows)` wie\n'
                '`quilt`, aber das Bild ist nur `columns · (size - overlap)` Pixel breit\n'
                'und `rows · (size - overlap)` hoch. Danach: {run_seamless}'),
}
HINTS = {
    'block': ['''Die Zeilen von `y` bis `y + size - 1`, und aus jeder davon die Farben
von `x` bis `x + size - 1`.'''],
    'links': ['''Zwei Schleifen: `i` über alle Zeilen des Blocks, `j` über die ersten
`overlap` Spalten. Das Pixel `candidate[i][j]` liegt über `out[y + i][x + j]`.'''],
    'oben': ['''Geh über alle Pixel des Blocks und frag für jedes, ob es in einem der
beiden Streifen liegt: links (`x > 0` und `j < overlap`) oder oben (`y > 0`
und `i < overlap`).'''],
    'auswahl': ['''Erst der kleinste Fehler `best`, dann jeder Index `i` mit
`errors[i] <= best * (1 + tolerance)`.'''],
    'quilt': ['''Zwei Blöcke nebeneinander liegen `size - overlap` Pixel auseinander. Das
Bild ist `rows · (size - overlap) + overlap` Pixel hoch und
`columns · (size - overlap) + overlap` breit; `blank` legt es an.''',
              '''Mach aus jeder Ecke von `positions` einmal vorher einen Block mit `block`.
Für jede Stelle im Bild: der Fehler jedes Blocks mit `{overlap_error}`, dann
`pick(choose(...))` als Index in diese Liste.'''],
    'kumuliert': ['''Am Rand gibt es nur zwei Felder darüber: In Spalte 0 fehlt das linke, in
der letzten Spalte das rechte.'''],
    'rueckweg': ['''Merk dir die Spalte `j` der Zeile darunter. Darüber kommen nur `j - 1`,
`j` und `j + 1` infrage, soweit es sie gibt. Am Ende dreh die Liste um, so
dass sie oben beginnt.'''],
    'naht': ['''Merk dir in einer Tabelle `keep` mit `size` mal `size` Wahrheitswerten,
welche Pixel aus dem Block kommen. Am Anfang ist alles `{true}`.''',
             '''Links: `path = cut(cumulative(e))`, dann ist in Zeile `i` jedes Pixel mit
`j < path[i]` `{false}`. Oben ist `e[j][i]` der Fehler in Spalte `j`, Zeile `i`,
und in Spalte `j` ist jedes Pixel mit `i < path[j]` `{false}`.''',
             '''Zum Schluss: Jedes Pixel mit `keep[i][j]` kommt nach `out[y + i][x + j]`.'''],
    'ringsum': ['''Der Block ragt rechts heraus, wenn `x + size` größer ist als die Breite
von `out`, unten, wenn `y + size` größer ist als die Höhe.'''],
    'nahtlos': ['''Der rechte Streifen sind die Spalten ab `first = size - overlap`. Sein
Schnitt `path[i]` zählt von dort; rechts davon, ab `first + path[i] + 1`, bleibt
`out`. Unten ebenso mit den Zeilen.''',
                '''`{quilt_seamless}` ist `quilt` mit `blank(rows * step, columns * step)`,
`{wrapped_error}` und `{paste_seamless}`.'''],
}
RUN = {
    'javascript': 'Wähl in `index.html` »{sample}« und »{mode}«.',
    'ruby': 'Führ `ruby run.rb {sample} {mode}` aus und öffne `result.png`.',
    'python': 'Führ `python3 run.py {sample} {mode}` aus und öffne `result.png`.',
    'dart': 'Führ `dart run run.dart {sample} {mode}` aus und öffne `result.png`.',
}
LABEL = {'bricks': 'Mauer', 'pebbles': 'Kiesel', 'coffee': 'Kaffeebohnen'}


def fmt(text, lang):
    kw = {'f': FILE.format(ext=EXT[lang])}
    for n in CAMEL:
        kw[n] = fname(n, lang)
    kw['TOLERANCE'], kw['STRIDE'] = ('tolerance', 'stride') if lang == 'dart' else ('TOLERANCE', 'STRIDE')
    kw['true'], kw['false'] = {'python': ('True', 'False')}.get(lang, ('true', 'false'))
    for key, sample, mode in [('run_random', 'bricks', 'random'), ('run_pebbles', 'pebbles', 'quilt'),
                              ('run_seamless', 'bricks', 'seamless')]:
        name = LABEL[sample] if lang == 'javascript' else sample
        m = {'random': 'random: Blöcke ohne Wahl'}.get(mode, mode) if lang == 'javascript' else mode
        kw[key] = RUN[lang].format(sample=name, mode=m)
    return text.format(**kw)


def code_task(tid, title):
    lines = [f'  - id: {tid}', f'    title: {title}', f'    file: {FILE.format(ext="js")}']
    for lang in LANGS:
        pre = '    ' if lang == 'javascript' else '      '
        if lang != 'javascript':
            lines.append(f'    {lang}:')
            lines.append(f'      file: {FILE.format(ext=EXT[lang])}')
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
        lines.append(f'{pre}  file: {FILE.format(ext=EXT[lang])}')
        lines.append(f'{pre}  cases:')
        for k, steps in enumerate(CODE[tid]):
            lines.append(f'{pre}    - call: {q(code(steps, lang))}')
            lines.append(f'{pre}      expect: {q(repr(evaluate(steps)))}')
            if (tid, k) in SAY:
                lines.append(f'{pre}      say: {q(fmt(SAY[(tid, k)], lang))}')
    return '\n'.join(lines) + '\n'


RAW = {}
RAW['vorhersage'] = '''  - id: vorhersage
    title: Mehr Mauer
    prediction: true
    prompt: |
      Du hast ein kleines Foto einer Mauer und brauchst eine große Fläche
      davon, für den Hintergrund einer Website oder eine Wand in einem Spiel.
      Wie wird die Fläche am ehesten so, dass man keine Stelle als Wiederholung
      oder Kante erkennt?
    check:
      type: choice
      options:
        - Stücke aus dem Foto nehmen, die an ihren Rändern zu ihren Nachbarn passen
        - Das Foto mehrmals nebeneinanderlegen
        - Zufällige Stücke aus dem Foto nebeneinanderlegen und die Kanten weichzeichnen
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Dann sieht man das Foto in regelmäßigen Abständen wieder und dort, wo seine Ränder aneinanderstoßen, eine Kante.
      - when: { picked: 2 }
        say: Weichzeichnen macht die Kanten unscharf, aber die Stücke passen trotzdem nicht zueinander. Das Paper zeigt das in Figure 2 (a).
'''
RAW['motivation'] = '''  - id: motivation
    title: Warum Blöcke?
    prompt: |
      Lies »1.2 Motivation«. Warum setzen Efros und Freeman ganze Blöcke statt,
      wie Efros und Leung 1999, ein Pixel nach dem anderen?
    check:
      type: choice
      options:
        - Die meisten Pixel stehen durch ihre Nachbarn ohnehin schon fest; für jedes einzeln zu suchen ist verschwendete Arbeit
        - Blöcke brauchen weniger Speicher als einzelne Pixel
        - Einzelne Pixel lassen sich nicht zufällig auswählen
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Vom Speicher steht in 1.2 nichts. Lies den Satz mit »know their fate«.
      - when: { picked: 2 }
        say: Efros und Leung wählen ihre Pixel durchaus zufällig, aus allen, deren Umgebung passt.
'''
RAW['wo-schneiden'] = '''  - id: wo-schneiden
    title: Wo schneiden?
    prediction: true
    prompt: |
      Zwei Blöcke überlappen sich, und einer muss im Streifen aufhören, wo der
      andere beginnt. Wo sollte die Grenze verlaufen, damit man sie am
      wenigsten sieht?
    check:
      type: choice
      options:
        - Wo sich die beiden Blöcke am wenigsten unterscheiden, auch wenn die Grenze dabei krumm wird
        - Gerade in der Mitte des Streifens
        - Am Rand des neuen Blocks, so dass er ganz bleibt
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Eine gerade Grenze schneidet mitten durch Steine und Ziegel, wo die Blöcke gerade nicht zueinander passen.
      - when: { picked: 2 }
        say: So entsteht dein Bild bisher, mit den geraden Kanten, die du siehst.
'''
RAW['kleine-bloecke'] = '''  - id: kleine-bloecke
    title: Kleine Blöcke
    prediction: true
    prompt: |
      Die Ziegel im Foto der Mauer sind etwa 20 Pixel lang. Was passiert, wenn
      du die Mauer mit Blöcken von 8 Pixeln quiltest?
    check:
      type: choice
      options:
        - Die Ziegel haben nicht mehr die richtige Länge, weil kein Block einen ganzen Ziegel enthält
        - Die Mauer wird genauer, weil kleine Blöcke besser zu ihren Nachbarn passen
        - Es ändert sich nichts, nur das Rechnen dauert länger
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Kleine Blöcke passen gut zu ihren Nachbarn, aber keiner weiß mehr, wo ein Ziegel aufhört.
      - when: { picked: 2 }
        say: Probier es aus, mit der Blockgröße 8 und 24 Blöcken je Zeile.
'''
RAW['kacheln'] = '''  - id: kacheln
    title: Zwei mal zwei
    prediction: true
    prompt: |
      Leg dein Bild aus `quilt` viermal nebeneinander, zwei mal zwei, wie ein
      Hintergrund einer Website, der sich wiederholt. Was wirst du sehen?
    check:
      type: choice
      options:
        - Kanten, wo die vier Bilder aneinanderstoßen
        - Keine Kanten, weil jedes Bild aus demselben Foto stammt
        - Kanten zwischen allen Blöcken
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Innen passt jeder Block zu seinen Nachbarn. Der rechte Rand des Bildes aber wurde nie mit dem linken verglichen.
      - when: { picked: 2 }
        say: Innen sind die Blöcke entlang ihrer Schnitte zusammengesetzt. Kanten bleiben nur dort, wo nie geschnitten wurde.
'''
RAW['schweigt'] = '''  - id: schweigt
    title: Die Toleranz
    prompt: |
      Das Paper wählt unter allen Blöcken bis zum 1,1-Fachen des besten
      Fehlers. Setz `{TOLERANCE}` in deinem Programm einmal auf 1 und einmal auf
      0 und quilte die Mauer jedes Mal mit zwei verschiedenen Zahlen für den
      Zufall. Was ändert sich, und warum?
    check:
      type: reflection
      min_words: 25
    sentence_starters: ["Mit 1", "Mit 0", "Das liegt daran, dass"]
    examples:
      - |
        Mit 1 passen die Fugen oft nicht mehr: Manche Ziegel sind versetzt
        oder brechen mitten ab. Mit 0 sieht die Mauer gut aus, aber beide
        Zahlen für den Zufall geben fast dieselbe Mauer. Das liegt daran,
        dass bei 0 nur der erste Block zufällig ist; danach gibt es für jeden
        Block nur einen besten.
      - |
        Mit 1 nimmt das Programm auch Blöcke, deren Fehler doppelt so groß ist,
        und man sieht die Kanten. Mit 0 ist nach dem ersten Block alles
        festgelegt. Das liegt daran, dass `choose` bei 0 nur den einen besten
        Index zurückgibt und `pick` dann nichts mehr zu wählen hat.
'''
RAW['steckbrief'] = '''  - id: steckbrief
    title: Steckbrief
    prompt: |
      Fass das Paper in vier Sätzen zusammen: das Problem, die Idee, das
      Ergebnis und eine Grenze, die du beim Nachbauen gefunden hast.
    check:
      type: reflection
      min_words: 40
    sentence_starters: ["Das Problem war, dass", "Die Idee von Efros und Freeman ist,", "Dabei kommt heraus, dass", "Eine Grenze ist,"]
    examples:
      - |
        Das Problem war, dass man aus einem kleinen Foto einer Textur mehr von
        derselben Textur machen will, und die Verfahren mit einzelnen Pixeln
        sehr langsam waren. Die Idee von Efros und Freeman ist, ganze Blöcke zu
        nehmen, die im überlappenden Streifen zu ihren Nachbarn passen, und sie
        entlang des billigsten Schnitts zusammenzusetzen. Dabei kommt heraus,
        dass Mauern, Kiesel und Kaffeebohnen mit wenigen Zeilen Code gut
        aussehen. Eine Grenze ist, dass die Blöcke groß genug für einen ganzen
        Ziegel sein müssen.
      - |
        Das Problem war, neue Textur zu erzeugen, die aussieht wie ein Foto,
        ohne es einfach zu wiederholen. Die Idee von Efros und Freeman ist ein
        Quilt aus Blöcken mit krummen Rändern, die dynamische Programmierung
        findet. Dabei kommt heraus, dass man kaum Nähte sieht. Eine Grenze ist,
        dass der Rand des Bildes nicht zum anderen Rand passt; dafür musste ich
        den Quilt um den Rand herum weiterführen.
'''
RAW['eigene'] = '''  - id: eigene
    title: Ein eigener Hintergrund
    extra: true
    prompt: |
      Mach ein Foto einer Textur, etwa von Holz, Rasen, Stoff oder einer
      Wand, schneide ein Stück von etwa 120 Pixeln Breite heraus und speichere
      es als PNG in deinem Ordner. Mach daraus mit `seamless` eine nahtlose
      Kachel und leg sie auf einer Website als Hintergrund an, mit
      `background-image: url(result.png);`. Beschreib, was du genommen hast,
      welche Blockgröße passte und wie der Hintergrund aussieht.
    check:
      type: reflection
      min_words: 20
    sentence_starters: ["Mein Foto zeigt", "Die Blockgröße", "Als Hintergrund"]
    examples:
      - |
        Mein Foto zeigt den Holztisch im Klassenraum. Die Blockgröße 20 war
        zu klein für die Maserung, mit 32 passte es. Als Hintergrund sieht man
        keine Kanten, aber wenn man genau hinschaut, wiederholt sich ein Astloch.
      - |
        Mein Foto zeigt Rasen. Die Blockgröße war fast egal, schon 12 sah gut
        aus. Als Hintergrund wirkt die Seite wie eine Wiese, ohne Kanten.
'''

ORDER = ['vorhersage', 'motivation', ('block', 'Ein Block'), ('abstand', 'Wie verschieden?'),
         ('links', 'Der Streifen links'), ('oben', 'Auch oben'), ('auswahl', 'Fast die besten'),
         ('quilt', 'Der Quilt'), 'wo-schneiden', ('kumuliert', 'Gleichung (1)'), ('rueckweg', 'Der Weg zurück'),
         ('naht', 'Entlang des Schnitts'), 'kleine-bloecke', 'kacheln', ('ringsum', 'Über den Rand'),
         ('nahtlos', 'Nahtlos'), 'schweigt', 'steckbrief', 'eigene']
out = ['# Aufgaben zu »Image Quilting« (Journal Club 6: Efros und Freeman 2001).',
       '# Erzeugt von bilder/make_tasks.py; die Texte dort ändern, nicht hier.',
       'format: 1', 'activity: image-quilting', 'tasks:']
for item in ORDER:
    if isinstance(item, tuple):
        out.append(code_task(*item))
    elif item == 'schweigt':
        # the constant has another name in Dart
        text = RAW[item].replace('`{TOLERANCE}`', '`TOLERANCE` (in Dart `tolerance`)')
        out.append(text)
    else:
        out.append(RAW[item])
open(os.path.join(os.path.dirname(HERE), 'tasks.yaml'), 'w').write('\n'.join(out))
print('tasks:', len(ORDER))


# --- task-examples.yaml: the solution passes, the starter fails; the stages
# tell the steps apart (whole blocks pass »quilt« but not »naht«)
EXTRA = {  # task: (stages that pass, stages that fail)
    'quilt': (['quilting-whole', 'quilting-cut'], []),
    'naht': (['quilting-cut'], ['quilting-whole']),
    'ringsum': ([], ['quilting-cut']),
    'nahtlos': ([], ['quilting-cut']),
}


def files(lang, src):
    return f'{{ {FILE.format(ext=EXT[lang])}: {src} }}'


ex = ['# Beispiele für die Prüfungen von »Image Quilting«: Die Lösung in stufen/',
      '# muss jede Prüfung bestehen, die Dateien vom Anfang (src/static/image-quilting)',
      '# keine. Erzeugt von bilder/make_tasks.py.',
      'format: 1', 'activity: image-quilting', 'examples:']
for item in ORDER:
    if not isinstance(item, tuple):
        continue
    tid = item[0]
    good, bad = EXTRA.get(tid, ([], []))
    ex.append(f'  {tid}:')
    for lang in LANGS:
        pre = '    ' if lang == 'javascript' else '      '
        if lang != 'javascript':
            ex.append(f'    {lang}:')
        e = EXT[lang]
        ex.append(f'{pre}pass:')
        for src in [f'stufen/quilting.{e}'] + [f'stufen/{g}.{e}' for g in good]:
            ex.append(f'{pre}  - files: {files(lang, src)}')
        ex.append(f'{pre}fail:')
        for src in [f'../../static/image-quilting/quilting.{e}'] + [f'stufen/{b}.{e}' for b in bad]:
            ex.append(f'{pre}  - files: {files(lang, src)}')
open(os.path.join(os.path.dirname(HERE), 'task-examples.yaml'), 'w').write('\n'.join(ex) + '\n')
print('examples written')
