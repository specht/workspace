"""Writes src/content/seam-carving/tasks.yaml: the code tasks in JavaScript
with variants in Ruby, Python and Dart, their expected values computed by
stufen/seam.py, and task-examples.yaml. The cases are written once as small
trees (calls, variables, lists) and turned into each language.

Every value is a whole number, so the checks compare exactly in every
language. Ties are common (a plain sky has energy 0), so the tasks say which
column wins: always the left one.

Edit the texts here, then, in the activity's folder:

    python3 bilder/make_tasks.py
"""
import importlib.util
import re
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
STUFEN = os.path.join(os.path.dirname(HERE), 'stufen')
sys.path.insert(0, STUFEN)
import seam as Q  # noqa: E402


def module(name):
    spec = importlib.util.spec_from_file_location(name.replace('-', '_'), os.path.join(STUFEN, f'{name}.py'))
    m = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(m)
    return m


LANGS = ['javascript', 'ruby', 'python', 'dart']
EXT = {'javascript': 'js', 'ruby': 'rb', 'python': 'py', 'dart': 'dart'}
CAMEL = {n: n.split('_')[0] + ''.join(w.capitalize() for w in n.split('_')[1:])
         for n in ['remove_columns', 'remove_pixels', 'remove_seam', 'carve_height', 'remove_object', 'first_seams',
                   'index_map', 'cumulative_forward', 'seam_forward', 'carve_forward']}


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


class Sample:               # a small picture from a formula
    # searched: the seams wind through the middle, e1 and forward energy differ
    FORMULAS = ['[(x * 38 + y * 35 + x * y * 86) % 256, (x * x * 74 + y * 68) % 256, (y * y * 19 + x * 47 + x * y * 31) % 256]',
                '[(x * 48 + y * 88 + x * y * 36) % 256, (x * x * 27 + y * 26) % 256, (y * y * 80 + x * 71 + x * y * 45) % 256]']

    def __init__(self, k=0, width=12, height=10):
        self.k, self.width, self.height = k, width, height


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
        f, w, h = Sample.FORMULAS[v.k], v.width, v.height
        return {'python': f'[[{f} for x in range({w})] for y in range({h})]',
                'ruby': f'Array.new({h}) {{ |y| Array.new({w}) {{ |x| {f} }} }}',
                'javascript': f'Array.from({{ length: {h} }}, (_, y) => Array.from({{ length: {w} }}, (_, x) => {f}))',
                'dart': f'List.generate({h}, (y) => List.generate({w}, (x) => {f}))'}[lang]
    if isinstance(v, list):
        return '[' + ', '.join(lit(x, lang) for x in v) + ']'
    assert isinstance(v, int) and not isinstance(v, bool), v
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


def evaluate(steps, mod=Q):
    names = dict(vars(mod))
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


S, R, M = Var('s'), Var('r'), Var('m')
LS = Let('s', Sample(0))
LS2 = Let('s', Sample(1, 8, 6))
A, B, C = [0, 0, 0], [9, 0, 0], [40, 20, 0]
TIES = [[A, A, B, B], [A, A, B, B]]           # columns 0, 2 and 3 have energy 0
TINY = [[A, C, C], [B, A, C]]
E = [[3, 5, 2, 6, 4, 7],
     [6, 1, 8, 3, 5, 2],
     [4, 7, 2, 9, 1, 6],
     [8, 3, 6, 2, 7, 5],
     [5, 9, 1, 4, 8, 3]]
NUMBERS = [[1, 2, 3, 4], [5, 6, 7, 8], [9, 10, 11, 12]]
MASK = Call('box', 12, 10, 4, 2, 5, 6)
CODE = {
    'energie': [[Call('energy', TINY)],
                [Call('energy', [[A, B, B]])],
                [Call('energy', [[A], [C], [B]])],
                [Call('energy', [[C]])],
                [LS, Let('r', Call('energy', S)), At(R, 0)],
                [LS, Let('r', Call('energy', S)), At(R, 9)]],
    'einfach': [[Call('remove_columns', TIES, 1)],
                [Call('remove_columns', TIES, 3)],
                [LS, Let('r', Call('remove_columns', S, 4)), [Size(R), Size(At(R, 0))]],
                [LS, Let('r', Call('remove_columns', S, 4)), At(R, 3)],
                [Call('remove_pixels', TIES, 1)],
                [Call('remove_pixels', TINY, 1)],
                [LS, Let('r', Call('remove_pixels', S, 4)), At(R, 3)],
                [LS, Let('r', Call('remove_pixels', S, 4)), At(R, 8)]],
    'kumuliert': [[Call('cumulative', E)],
                  [Call('cumulative', [[3, 1, 2]])],
                  [Call('cumulative', [[2], [5], [1]])],
                  [LS, Let('r', Call('cumulative', Call('energy', S))), At(R, 9)]],
    'naht': [[Call('seam', Call('cumulative', E))],
             [Call('seam', [[1, 1, 2], [3, 2, 2]])],
             [Call('seam', [[5, 0, 9, 9], [9, 9, 9, 1]])],
             [Call('seam', [[4], [6]])],
             [LS, Call('seam', Call('cumulative', Call('energy', S)))]],
    'entfernen': [[Call('remove_seam', NUMBERS, [0, 2, 3])],
                  [Call('remove_seam', TINY, [1, 0])],
                  [LS, Let('r', Call('remove_seam', S, [0, 1, 2, 3, 4, 5, 6, 7, 8, 9])), At(R, 9)],
                  [Let('m', NUMBERS), Call('remove_seam', M, [1, 1, 1]), M]],
    'schmaler': [[LS, Let('r', Call('carve', S, 3)), [Size(R), Size(At(R, 0))]],
                 [LS, Let('r', Call('carve', S, 3)), At(R, 0)],
                 [LS, Let('r', Call('carve', S, 3)), At(R, 7)],
                 [LS, Let('r', Call('carve', S, 0)), At(R, 5)]],
    'quer': [[Call('transpose', NUMBERS)],
             [Call('transpose', [[7, 8]])],
             [LS, Let('r', Call('carve_height', S, 2)), [Size(R), Size(At(R, 0))]],
             [LS, Let('r', Call('carve_height', S, 2)), At(R, 4)]],
    'objekt': [[LS, Let('r', Call('remove_object', S, MASK)), [Size(R), Size(At(R, 0))]],
               [LS, Let('r', Call('remove_object', S, MASK)), At(R, 4)],
               [LS, Let('r', Call('remove_object', S, Call('box', 12, 10, 3, 0, 3, 9))), At(R, 1)],
               [LS, Let('r', Call('remove_object', S, Call('box', 12, 10, 0, 0, -1, -1))), At(R, 2)]],
    'erste-naehte': [[LS, Call('first_seams', S, 1)],
                     [LS, Call('first_seams', S, 3)],
                     [LS2, Call('first_seams', S, 4)]],
    'breiter': [[LS, Let('r', Call('widen', S, 3)), [Size(R), Size(At(R, 0))]],
                [LS, Let('r', Call('widen', S, 3)), At(R, 0)],
                [LS, Let('r', Call('widen', S, 3)), At(R, 6)],
                [LS2, Let('r', Call('widen', S, 8)), At(R, 2)],
                [LS, Let('r', Call('widen', S, 0)), At(R, 4)]],
    'index': [[LS2, Call('index_map', S, 3)],
              [LS2, Call('index_map', S, 0)],
              [LS2, Let('r', Call('resize', S, Call('index_map', S, 3), 6)), At(R, 2)],
              [LS2, Let('r', Call('resize', S, Call('index_map', S, 3), 8)), At(R, 5)],
              [LS2, Let('r', Call('resize', S, Call('index_map', S, 3), 5)), [Size(R), Size(At(R, 0))]]],
    'kosten': [[LS, Call('costs', S, 2, 3)],
               [LS, Call('costs', S, 7, 0)],
               [LS, Call('costs', S, 4, 11)],
               [LS, Call('costs', S, 0, 5)],
               [Call('costs', TINY, 1, 1)]],
    'vorwaerts': [[Call('cumulative_forward', TINY)],
                  [LS2, Call('cumulative_forward', S)],
                  [LS2, Call('seam_forward', S, Call('cumulative_forward', S))],
                  [LS, Call('seam_forward', S, Call('cumulative_forward', S))],
                  [LS, Let('r', Call('carve_forward', S, 3)), [Size(R), Size(At(R, 0))]],
                  [LS, Let('r', Call('carve_forward', S, 3)), At(R, 5)]],
}
expected = {t: [evaluate(c) for c in CODE[t]] for t in CODE}

# --- what must hold for the cases --------------------------------------------
# the tie cases tell the left from the right column
assert expected['einfach'][0] == [[A, B, B], [A, B, B]], expected['einfach'][0]
# the path of the drawing has no tie on its way up
Mx, path = Q.cumulative(E), Q.seam(Q.cumulative(E))
assert Mx[-1].count(min(Mx[-1])) == 1
for y in range(len(E) - 1):
    above = Mx[y][max(0, path[y + 1] - 1):path[y + 1] + 2]
    assert above.count(min(above)) == 1, (y, above)
# the seams in the original columns differ from the seams as carve finds them
naive = []
pic = evaluate([LS, S])
for _ in range(3):
    p = Q.seam(Q.cumulative(Q.energy(pic)))
    naive.append(p)
    pic = Q.remove_seam(pic, p)
assert naive != expected['erste-naehte'][1]
# forward energy finds another seam than e1 in the check
assert expected['vorwaerts'][3] != expected['naht'][4]
# the seams of the checks wind through the middle of the picture
for p in (expected['naht'][4], expected['vorwaerts'][3]):
    assert 0 < min(p) and max(p) < 11 and len(set(p)) > 2, p
# remove_seam does not change its argument
assert expected['entfernen'][3] == NUMBERS
# the object is gone: fewer columns than before
assert expected['objekt'][0][1] < 12

SAY = {
    ('energie', 0): 'In der letzten Spalte zählt der linke Nachbar, in der letzten Zeile der darüber.',
    ('energie', 1): 'Ein Bild mit nur einer Zeile hat keinen Nachbarn darunter oder darüber: Dieser Teil fällt weg.',
    ('energie', 3): 'Ein einzelnes Pixel hat keine Nachbarn und die Energie 0.',
    ('einfach', 0): 'Bei gleicher Summe fällt zuerst die linke Spalte weg.',
    ('einfach', 4): 'Bei gleicher Energie fällt in jeder Zeile zuerst das linke Pixel weg.',
    ('kumuliert', 1): 'Hat `e` nur eine Zeile, ist M diese Zeile.',
    ('kumuliert', 2): 'In einer einzigen Spalte gibt es über jedem Wert nur einen.',
    ('naht', 1): 'Bei Gleichstand gewinnt die linke Spalte, unten wie auf dem Weg nach oben.',
    ('naht', 2): 'Der Weg darf nur eine Spalte weit nach links oder rechts gehen: Von Spalte 3 erreicht er Spalte 1 nicht.',
    ('entfernen', 3): 'Gib ein neues Raster zurück und lass `grid` selbst, wie es ist.',
    ('schmaler', 3): 'Mit `k` 0 bleibt das Bild, wie es ist.',
    ('quer', 1): 'Aus einer Zeile mit zwei Zahlen werden zwei Zeilen mit einer.',
    ('objekt', 3): 'Ist kein Pixel markiert, bleibt das Bild, wie es ist.',
    ('erste-naehte', 1): 'Die zweite und dritte Naht stehen in den Spalten des ursprünglichen Bildes, nicht in denen des schmaleren.',
    ('breiter', 4): 'Mit `k` 0 bleibt das Bild, wie es ist.',
    ('index', 1): 'Mit `k` 0 bekommt jedes Pixel den Index 0.',
    ('index', 3): 'Mit der vollen Breite bleibt jede Zeile ganz.',
    ('kosten', 1): 'Links fehlt der Nachbar: Nimm statt seiner das Pixel selbst.',
    ('kosten', 3): 'In der obersten Zeile fehlt das Pixel darüber: Nimm statt seiner das Pixel selbst.',
    ('vorwaerts', 0): 'Die erste Zeile von M ist CU jedes Pixels.',
}

FILE = 'seam/seam.{ext}'
PROMPT = {
    'energie': ('Schreib in `{f}` die Funktion `energy(picture)`: die Energie\n'
                '\\\\(e_1\\\\) aus Gleichung (1) für jedes Pixel, als {list} von Zeilen mit ganzen\n'
                'Zahlen. Die Energie eines Pixels ist `difference` zu seinem rechten\n'
                'Nachbarn plus `difference` zu dem darunter. In der letzten Spalte nimm\n'
                'statt des rechten den linken Nachbarn, in der letzten Zeile statt dem\n'
                'darunter den darüber. Hat das Bild nur eine Spalte, fällt der erste Teil\n'
                'weg, hat es nur eine Zeile, der zweite. Danach: {run_energy}'),
    'einfach': ('Schreib zwei Strategien aus Figure 2. `{remove_columns}(picture, k)`,\n'
                'Figure 2 (c): Rechne die Energie einmal aus, zähl sie für jede Spalte\n'
                'zusammen und lass die `k` Spalten mit der kleinsten Summe weg, bei\n'
                'gleicher Summe zuerst die linke. `{remove_pixels}(picture, k)`, Figure 2\n'
                '(e): Lass in jeder Zeile die `k` Pixel mit der kleinsten Energie weg, bei\n'
                'gleicher Energie zuerst das linke. Was übrig bleibt, behält seine\n'
                'Reihenfolge. Danach: {run_columns} Und dann `pixels`.'),
    'kumuliert': ('Schreib `cumulative(e)` nach der Gleichung für \\\\(M\\\\) in Abschnitt 3: Die\n'
                  'erste Zeile ist die erste Zeile von `e`. Danach ist `M[y][x]` der Wert\n'
                  '`e[y][x]` plus der kleinste der drei Werte darüber, `M[y - 1][x - 1]`,\n'
                  '`M[y - 1][x]` und `M[y - 1][x + 1]`, soweit sie im Bild liegen.'),
    'naht': ('Schreib `seam({M})`: die billigste Naht als {list} der Spalten, von der\n'
             'obersten bis zur untersten Zeile. Sie endet in der letzten Zeile beim\n'
             'kleinsten Wert von \\\\(M\\\\). Von dort geht sie Zeile für Zeile nach oben, jedes\n'
             'Mal zum kleinsten der höchstens drei Werte direkt darüber. Bei Gleichstand\n'
             'nimm immer die linke Spalte. Danach: {run_seam}'),
    'entfernen': ('Schreib `{remove_seam}(grid, path)`: ein neues Raster, in dem jede Zeile\n'
                  '`y` das Element in Spalte `path[y]` verloren hat. `grid` kann ein Bild\n'
                  'sein, aber auch eine {list} von Zeilen mit Zahlen oder eine Maske; die\n'
                  'Funktion soll mit allem gehen und `grid` selbst nicht verändern.'),
    'schmaler': ('Schreib `carve(picture, k)` nach Abschnitt 4.1: `k`-mal die Energie\n'
                 'berechnen, die billigste Naht suchen und sie entfernen. Gib das schmalere\n'
                 'Bild zurück. Danach: {run_narrow}'),
    'quer': ('Schreib `transpose(grid)`, das Zeilen und Spalten vertauscht:\n'
             '`transpose(grid)[x][y]` ist `grid[y][x]`. Dann `{carve_height}(picture, k)`:\n'
             'das Bild um `k` waagerechte Nähte niedriger, mit `carve` auf dem gedrehten\n'
             'Bild. Danach: {run_lower}'),
    'objekt': ('Schreib `{remove_object}(picture, mask)` nach Abschnitt 4.6: Solange in\n'
               '`mask` noch ein Pixel {true} ist, setz die Energie dieser Pixel auf `{REMOVE}`,\n'
               'such die billigste Naht und entferne sie aus dem Bild und aus der Maske.\n'
               'Gib das schmalere Bild zurück. Danach: {run_mast}'),
    'erste-naehte': ('Schreib `{first_seams}(picture, k)`: die ersten `k` Nähte, die `carve`\n'
                     'entfernen würde, als {list} von Nähten, aber jede in den Spalten des\n'
                     'ursprünglichen Bildes. Nach der ersten Naht ist das Bild schmaler, und\n'
                     'Spalte 10 ist dort nicht mehr unbedingt Spalte 10 des Bildes vom Anfang.\n'
                     'Danach: {run_seams}'),
    'breiter': ('Schreib `widen(picture, k)` nach Abschnitt 4.3: Such mit `{first_seams}`\n'
                'die ersten `k` Nähte. Dann bekommt jedes Pixel, durch das eine dieser\n'
                'Nähte läuft, rechts neben sich ein neues Pixel: in jedem Kanal der\n'
                'Mittelwert aus ihm und seinem rechten Nachbarn im ursprünglichen Bild,\n'
                'abgerundet. In der letzten Spalte ist das neue Pixel eine Kopie. Danach:\n'
                '{run_widen} Und dann `back`.'),
    'index': ('Schreib `{index_map}(picture, k)` nach Abschnitt 5: eine {list} von Zeilen\n'
              'so groß wie das Bild. Jedes Pixel, das die Naht mit der Nummer `t` der\n'
              'ersten `k` Nähte entfernt, bekommt `t`, wobei die erste Naht die Nummer 0\n'
              'hat; alle anderen Pixel bekommen `k`. Dann `resize(picture, {V}, width)`:\n'
              'in jeder Zeile die Pixel, deren Index mindestens so groß ist wie die\n'
              'Breite des Bildes minus `width`, in ihrer Reihenfolge. Danach: {run_index}'),
    'kosten': ('Schreib `costs(picture, y, x)`: die drei Kosten `[CL, CU, CR]` für das\n'
               'Pixel in Zeile `y` und Spalte `x`, mit `difference` statt des Betrags.\n'
               'CU ist der Unterschied zwischen dem linken und dem rechten Nachbarn. CL\n'
               'ist CU plus der Unterschied zwischen dem Pixel darüber und dem linken\n'
               'Nachbarn, CR ist CU plus der Unterschied zwischen dem Pixel darüber und\n'
               'dem rechten Nachbarn. Liegt eines dieser Pixel außerhalb des Bildes, nimm\n'
               'statt seiner das Pixel in Zeile `y` und Spalte `x` selbst.'),
    'vorwaerts': ('Schreib drei Funktionen mit Vorwärts-Energie. `{cumulative_forward}(picture)`:\n'
                  'Die erste Zeile von \\\\(M\\\\) ist CU jedes Pixels. Danach ist `M[y][x]` der\n'
                  'kleinste Wert von `M[y - 1][x - 1] + CL`, `M[y - 1][x] + CU` und\n'
                  '`M[y - 1][x + 1] + CR`, soweit die Pixel darüber im Bild liegen, mit den\n'
                  'Kosten des Pixels in Zeile `y` und Spalte `x`. `{seam_forward}(picture, {M})`:\n'
                  'der Rückweg wie bei `seam`, aber von Spalte `x` in Zeile `y` geht es zu\n'
                  'der Spalte darüber, bei der der Wert von \\\\(M\\\\) plus die Kosten dieses Schritts\n'
                  'am kleinsten ist; bei Gleichstand links. `{carve_forward}(picture, k)` wie\n'
                  '`carve`, mit diesen beiden. Danach: {run_forward}'),
}
HINTS = {
    'energie': ['''Zwei Schleifen, `y` außen, `x` innen. Der rechte Nachbar ist `picture[y][x + 1]`,
wenn `x + 1` kleiner ist als die Breite, sonst `picture[y][x - 1]`.'''],
    'einfach': ['''Für die Spalten: eine {list} `sums` mit einer Summe je Spalte. Sortier die
Spaltennummern nach ihrer Summe, bei gleicher Summe nach der Nummer, und nimm
die ersten `k`. Dann bau jede Zeile neu, ohne diese Spalten.''',
                '''Für die Pixel gilt dasselbe in jeder Zeile für sich, mit `e[y][x]` statt der
Summe.'''],
    'kumuliert': ['''Das ist dieselbe Rechnung wie `cumulative` in Image Quilting, nur über das
ganze Bild. Am Rand gibt es über einem Wert nur zwei: links von Spalte 0 und
rechts von der letzten Spalte liegt nichts.'''],
    'naht': ['''Wie `cut` in Image Quilting. Beginn mit der Spalte des kleinsten Werts der
letzten Zeile, füg die Spalten von unten nach oben an und dreh die {list} am
Ende um.'''],
    'entfernen': ['''Jede neue Zeile besteht aus den Elementen vor `path[y]` und denen danach.'''],
    'schmaler': ['''Eine Schleife: `{remove_seam}(picture, seam(cumulative(energy(picture))))`.'''],
    'quer': ['''`transpose` hat so viele Zeilen, wie `grid` Spalten hat. Für `{carve_height}`
drehst du das Bild, rufst `carve` auf und drehst das Ergebnis zurück.'''],
    'objekt': ['''Prüf in einer Schleife, ob irgendein Pixel der Maske noch {true} ist. Nach
jeder Naht ist auch die Maske eine Spalte schmaler: `{remove_seam}` geht mit
ihr genauso.'''],
    'erste-naehte': ['''Leg ein Raster `places` an, so groß wie das Bild, in dem jedes Element seine
Spalte im ursprünglichen Bild ist: in jeder Zeile 0, 1, 2 und so weiter.
Entferne jede Naht aus dem Bild und aus `places`.''',
                     '''Bevor du eine Naht entfernst, schlag in `places` nach, welche ursprüngliche
Spalte jedes ihrer Pixel hat.'''],
    'breiter': ['''Merk dir für jede Zeile, welche Spalten verdoppelt werden. Dann bau jede Zeile
neu: jedes Pixel, und dahinter das neue, wenn seine Spalte dabei ist.'''],
    'index': ['''Beginn mit einem Raster voller `k`. Für jede Naht aus `{first_seams}` mit ihrer
Nummer `t` bekommt in jeder Zeile `y` das Pixel in ihrer Spalte den Wert `t`.'''],
    'kosten': ['''Eine kleine Funktion für ein Pixel: ist es im Bild, gib es zurück, sonst das
Pixel in Zeile `y` und Spalte `x`. Damit holst du den linken und den rechten
Nachbarn und das Pixel darüber.'''],
    'vorwaerts': ['''Ruf für jedes Pixel einmal `costs` auf und vergleich die höchstens drei
Möglichkeiten.''',
                  '''Im Rückweg brauchst du die Kosten des Pixels, von dem du kommst: In Zeile `y`
und Spalte `x` gehört `CL` zum Schritt nach `x - 1` darüber, `CU` zu `x`, `CR` zu
`x + 1`.'''],
}
RUN = {
    'javascript': 'Wähl in `index.html` »{scene}«.',
    'ruby': 'Führ `ruby run.rb {scene}` aus und öffne `result.png`.',
    'python': 'Führ `python3 run.py {scene}` aus und öffne `result.png`.',
    'dart': 'Führ `dart run run.dart {scene}` aus und öffne `result.png`.',
}
RUN_INDEX = {
    'javascript': 'Wähl in `index.html` »index« und zieh den Schieberegler.',
    'ruby': 'Führ `ruby run.rb index` aus und öffne `multisize.html` mit »Go Live«.',
    'python': 'Führ `python3 run.py index` aus und öffne `multisize.html` mit »Go Live«.',
    'dart': 'Führ `dart run run.dart index` aus und öffne `multisize.html` mit »Go Live«.',
}


def fmt(text, lang):
    kw = {'f': FILE.format(ext=EXT[lang])}
    for n in CAMEL:
        kw[n] = fname(n, lang)
    kw['REMOVE'] = 'remove' if lang == 'dart' else 'REMOVE'
    kw['M'] = 'm' if lang in ('ruby', 'dart') else 'M'
    kw['V'] = 'v' if lang in ('ruby', 'dart') else 'V'
    kw['true'] = '`True`' if lang == 'python' else '`true`'
    kw['list'] = 'Liste' if lang in ('python', 'dart') else 'Array'
    for scene in ('energy', 'columns', 'seam', 'narrow', 'lower', 'mast', 'seams', 'widen', 'forward'):
        kw[f'run_{scene}'] = RUN[lang].format(scene=scene)
    kw['run_index'] = RUN_INDEX[lang]
    text = text.format(**kw)
    if lang in ('ruby', 'dart'):          # the parameter is m there, M would be a constant in Ruby
        text = text.replace('`M[', '`m[')
    # Markdown reads two underscores in a formula as emphasis
    return re.sub(r'\\\\\(.*?\\\\\)', lambda m: m.group(0).replace('_', '\\_'), text, flags=re.S)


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
            lines.append(f'{pre}      expect: {q(repr(expected[tid][k]))}')
            if (tid, k) in SAY:
                lines.append(f'{pre}      say: {q(fmt(SAY[(tid, k)], lang))}')
    return '\n'.join(lines) + '\n'


RAW = {}
RAW['vorhersage'] = '''  - id: vorhersage
    title: Ein Drittel schmaler
    prediction: true
    prompt: |
      Das Foto des Leuchtturms soll ein Drittel schmaler werden, ohne dass der
      Leuchtturm dünner wird. Welche Idee verspricht am meisten?
    check:
      type: choice
      options:
        - In jeder Zeile ein Pixel weglassen, das sich kaum von seinen Nachbarn unterscheidet, auf einem zusammenhängenden Weg von oben nach unten, und das oft wiederholen
        - Das ganze Foto auf zwei Drittel seiner Breite zusammendrücken
        - Links und rechts je ein Sechstel abschneiden
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Dann wird der Leuchtturm genauso dünner wie alles andere.
      - when: { picked: 2 }
        say: Dann fehlen der Mast und das halbe Haus. Was am Rand liegt, ist beim Abschneiden immer weg, auch wenn es wichtig ist.
'''
RAW['figure-3'] = '''  - id: figure-3
    title: Figure 3
    prompt: |
      Lies den Abstract, die Introduction und Abschnitt 3 bis zu Gleichung (1)
      und sieh dir Figure 2 und Figure 3 an. Welche Strategie behält am meisten
      Energie, und warum nehmen Avidan und Shamir sie trotzdem nicht?
    check:
      type: choice
      options:
        - Überall die Pixel mit der kleinsten Energie wegzulassen, Figure 2 (f), aber dann hat jede Zeile eine andere Länge, und das Bild ist kein Rechteck mehr
        - Nähte, Figure 2 (d), aber sie sind zu langsam
        - Abschneiden, Figure 2 (b), aber dann fehlt der Rand
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Nähte behalten weniger Energie als (f) und (e). Avidan und Shamir nehmen sie, weil sie Energie und ein unversehrtes Bild am besten verbinden.
      - when: { picked: 2 }
        say: Abschneiden behält in Figure 3 am wenigsten Energie.
'''
RAW['pixel-vorhersage'] = '''  - id: pixel-vorhersage
    title: Das billigste Pixel jeder Zeile
    prediction: true
    prompt: |
      Was passiert mit dem Leuchtturm, wenn in jeder Zeile die 112 Pixel mit
      der kleinsten Energie wegfallen?
    check:
      type: choice
      options:
        - Er zerfällt in gegeneinander verschobene Streifen
        - Er bleibt, wie er ist, weil nur Himmel und Gras wegfallen
        - Er wird gleichmäßig dünner
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: In den Zeilen mit dem Turm gibt es links und rechts nicht überall 112 Pixel Himmel mit wenig Energie. Und jede Zeile verliert ihre Pixel in anderen Spalten.
      - when: { picked: 2 }
        say: Jede Zeile entscheidet für sich, ohne auf die Zeile darüber zu achten.
'''
RAW['breiter-vorhersage'] = '''  - id: breiter-vorhersage
    title: Immer die billigste Naht?
    prediction: true
    prompt: |
      Um ein Bild eine Spalte breiter zu machen, kann man die billigste Naht
      verdoppeln. Was passiert, wenn man das 64-mal hintereinander macht, mit
      der billigsten Naht des jeweils breiteren Bildes?
    check:
      type: choice
      options:
        - Es wird fast immer dieselbe Naht verdoppelt, und dort zieht sich ein Streifen in die Breite
        - Die Nähte verteilen sich gleichmäßig über das Bild
        - Das Bild sieht aus wie gleichmäßig in die Breite gezogen
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Die neue Naht ist eine Kopie der alten, mit genauso wenig Energie. Die billigste Naht des breiteren Bildes liegt wieder dort.
      - when: { picked: 2 }
        say: Gleichmäßig wäre es nur, wenn jede Spalte einmal verdoppelt würde. Die billigste Naht ist aber immer wieder die Kopie der letzten.
'''
RAW['knick'] = '''  - id: knick
    title: Der Knick im Turm
    prompt: |
      Sieh dir in `narrow` den Fuß des Leuchtturms an, links unten. Dort springt
      die Kante des Turms ein Stück nach außen, obwohl `carve` nur Pixel mit
      wenig Energie entfernt hat. Wie kommt das?
    check:
      type: choice
      options:
        - Fehlt ein Pixel, werden seine Nachbarn links und rechts zu Nachbarn. Sind sie verschieden, entsteht eine neue Kante, und die zählt die Energie nicht mit
        - Die Energie ist am Rand des Turms falsch berechnet
        - Eine Naht ist mitten durch den Turm gelaufen, weil der Turm innen fast einfarbig ist
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Die Energie ist dort hoch, wie Gleichung (1) es sagt. Es geht darum, was nach dem Entfernen neben wem liegt.
      - when: { picked: 2 }
        say: Dann wäre der Turm schmaler geworden. Sieh dir die Kante an, nicht die Breite.
'''
RAW['schweigt'] = '''  - id: schweigt
    title: Am Rand
    prompt: |
      Wo ein Nachbar außerhalb des Bildes liegt, nimmt `costs` das Pixel selbst.
      Ändere `costs` so, dass ein Unterschied mit einem Pixel außerhalb einfach
      0 zählt, und schau dir `forward` an. Was passiert, und warum? Stell
      `costs` danach zurück.
    check:
      type: reflection
      min_words: 25
    sentence_starters: ["Mit 0 am Rand", "Eine Naht", "Deshalb"]
    examples:
      - |
        Mit 0 am Rand kostet eine Naht, die ganz am linken Rand nach unten
        läuft, gar nichts, weil links nichts ist und keine Kante entsteht.
        Deshalb entfernt `carve_forward` immer wieder die linke Spalte, wie beim
        Abschneiden, und am Ende fehlt sogar ein Stück vom Leuchtturm.
      - |
        Eine Naht am Rand hat dann keine Kosten, egal was dort im Bild ist.
        Deshalb frisst das Programm das Bild von der Seite her ab. Das Paper
        von 2008 sagt nicht, was am Rand gilt, und man muss es selbst
        entscheiden.
'''
RAW['steckbrief'] = '''  - id: steckbrief
    title: Steckbrief
    prompt: |
      Fass das Paper in vier Sätzen zusammen: das Problem, die Idee, das
      Ergebnis und eine Grenze, die du beim Nachbauen gefunden hast.
    check:
      type: reflection
      min_words: 40
    sentence_starters: ["Das Problem war, dass", "Die Idee des Papers ist,", "Dabei kommt heraus, dass", "Eine Grenze ist,"]
    examples:
      - |
        Das Problem war, dass ein Bild beim Skalieren verzerrt wird und beim
        Abschneiden seinen Rand verliert, wenn es eine andere Größe braucht.
        Die Idee des Papers ist, immer wieder eine Naht aus Pixeln mit wenig
        Energie zu entfernen, die von oben nach unten durch das Bild läuft und
        mit dynamischer Programmierung gefunden wird. Dabei kommt heraus, dass
        der Leuchtturm so breit bleibt, wie er war, während Himmel und Gras
        schmaler werden. Eine Grenze ist, dass am Fuß des Turms ein Knick
        entsteht, weil die Energie nicht an die neuen Kanten denkt.
      - |
        Das Problem war, Bilder an jede Breite anzupassen, etwa auf einer
        Webseite. Die Idee des Papers ist, Pixel zu entfernen oder zu
        verdoppeln, die niemand vermisst, entlang zusammenhängender Nähte.
        Dabei kommt heraus, dass man sogar einen Mast verschwinden lassen und
        das Bild danach wieder verbreitern kann. Eine Grenze ist, dass ein
        Bild ohne unwichtige Gebiete keine billigen Nähte hat.
'''
RAW['reihenfolge'] = '''  - id: reihenfolge
    title: Erst schmaler oder erst niedriger?
    prompt: |
      Ergänze `run` um zwei Szenen: Der Leuchtturm wird 40 Nähte schmaler und 40
      niedriger, einmal erst schmaler und dann niedriger, einmal umgekehrt.
      Vergleich die beiden Bilder. Was schlägt Abschnitt 4.2 vor, um die beste
      Reihenfolge zu finden?
    check:
      type: reflection
      min_words: 25
    sentence_starters: ["Die beiden Bilder", "Abschnitt 4.2", "Die Tabelle"]
    examples:
      - |
        Die beiden Bilder sind gleich groß und sehen fast gleich aus, aber
        Pixel für Pixel sind die meisten verschieden, weil die Nähte anders
        liefen. Abschnitt 4.2 rechnet mit einer
        Tabelle T aus, was jede Größe mindestens kostet, und nimmt in jedem
        Schritt die billigere Richtung. Die Tabelle wird wieder mit
        dynamischer Programmierung gefüllt.
      - |
        Die beiden Bilder unterscheiden sich, weil nach den ersten Nähten
        andere Pixel nebeneinander liegen. Abschnitt 4.2 schlägt eine Tabelle
        T vor, in der für jede Zahl von waagerechten und senkrechten Nähten
        steht, was der billigste Weg dorthin kostet.
'''
RAW['eigene'] = '''  - id: eigene
    title: Ein eigenes Foto
    extra: true
    prompt: |
      Mach ein Foto, das schmaler werden soll, zum Beispiel vom Schulhof oder
      von einer Landschaft, verkleinere es auf etwa 250 Pixel Breite, speichere
      es als PNG und mach es mit `carve` und mit `{carve_forward}` ein Drittel
      schmaler; dafür ergänzt du `run` um eine Szene. Wo geht es gut, wo
      nicht? Schau dir Figure 16 an: Liegt es an zu viel Inhalt oder an der
      Anordnung?
    check:
      type: reflection
      min_words: 25
    sentence_starters: ["Mein Foto zeigt", "Gut geht es", "Nicht gut", "Wie in Figure 16"]
    examples:
      - |
        Mein Foto zeigt den Schulhof mit zwei Bäumen und viel Himmel. Gut geht
        es oben, der Himmel wird einfach schmaler. Nicht gut sieht der Zaun
        aus, er hat Knicke. Wie in Figure 16 liegt es an der Anordnung: Der
        Zaun geht durch das ganze Bild, und jede Naht muss ihn kreuzen.
      - |
        Mein Foto zeigt ein Regal voller Bücher. Gut geht es fast nirgends.
        Nicht gut sind die Buchrücken, die schief und schmaler werden. Wie in
        Figure 16 links ist zu viel Inhalt im Bild, es gibt keine Pixel, die
        niemand vermisst.
'''

ORDER = ['vorhersage', 'figure-3', ('energie', 'Die Energie'), 'pixel-vorhersage',
         ('einfach', 'Spalten und Pixel'), ('kumuliert', 'Die billigsten Wege'), ('naht', 'Die billigste Naht'),
         ('entfernen', 'Eine Naht entfernen'), ('schmaler', 'Schmaler'), ('quer', 'Niedriger'),
         ('objekt', 'Wo ist der Mast?'), ('erste-naehte', 'Die ersten Nähte'), 'breiter-vorhersage',
         ('breiter', 'Breiter'), ('index', 'Ein Bild für jede Breite'), 'knick', ('kosten', 'Was eine Naht anrichtet'),
         ('vorwaerts', 'Vorwärts'), 'schweigt', 'steckbrief', 'reihenfolge', 'eigene']

if __name__ == '__main__':
    out = ['# Aufgaben zu »Seam Carving« (Journal Club 8: Avidan und Shamir 2007).',
           '# Erzeugt von bilder/make_tasks.py; die Texte dort ändern, nicht hier.',
           'format: 1', 'activity: seam-carving', 'tasks:']
    for item in ORDER:
        if isinstance(item, tuple):
            out.append(code_task(*item))
        elif item == 'eigene':
            out.append(RAW[item].replace('`{carve_forward}`', '`carve_forward` (in JS und Dart `carveForward`)'))
        else:
            out.append(RAW[item])
    open(os.path.join(os.path.dirname(HERE), 'tasks.yaml'), 'w').write('\n'.join(out))
    print('tasks:', len(ORDER))

    # task-examples.yaml: the solution passes, the starter fails; the stages
    # tell the steps apart
    NARROW = ['energie', 'einfach', 'kumuliert', 'naht', 'entfernen', 'schmaler', 'quer']
    INSERT = ['objekt', 'erste-naehte', 'breiter', 'index']
    FORWARD = ['kosten', 'vorwaerts']
    narrow, insert = module('seam-narrow'), module('seam-insert')
    for t in NARROW:
        assert [evaluate(c, narrow) for c in CODE[t]] == expected[t], ('seam-narrow', t)
    for t in NARROW + INSERT:
        assert [evaluate(c, insert) for c in CODE[t]] == expected[t], ('seam-insert', t)
    EXTRA = {}
    for t in NARROW:
        EXTRA[t] = (['seam-narrow', 'seam-insert'], [])
    for t in INSERT:
        EXTRA[t] = (['seam-insert'], ['seam-narrow'])
    for t in FORWARD:
        EXTRA[t] = ([], ['seam-insert'])

    def files(lang, src):
        return f'{{ {FILE.format(ext=EXT[lang])}: {src} }}'

    ex = ['# Beispiele für die Prüfungen von »Seam Carving«: Die Lösung in stufen/',
          '# muss jede Prüfung bestehen, die Dateien vom Anfang (src/static/seam-carving)',
          '# keine. Erzeugt von bilder/make_tasks.py.',
          'format: 1', 'activity: seam-carving', 'examples:']
    for item in ORDER:
        if not isinstance(item, tuple):
            continue
        tid = item[0]
        good, bad = EXTRA[tid]
        ex.append(f'  {tid}:')
        for lang in LANGS:
            pre = '    ' if lang == 'javascript' else '      '
            if lang != 'javascript':
                ex.append(f'    {lang}:')
            e = EXT[lang]
            ex.append(f'{pre}pass:')
            for src in [f'stufen/seam.{e}'] + [f'stufen/{g}.{e}' for g in good]:
                ex.append(f'{pre}  - files: {files(lang, src)}')
            ex.append(f'{pre}fail:')
            for src in ['../../static/seam-carving/seam.' + e] + [f'stufen/{b}.{e}' for b in bad]:
                ex.append(f'{pre}  - files: {files(lang, src)}')
    open(os.path.join(os.path.dirname(HERE), 'task-examples.yaml'), 'w').write('\n'.join(ex) + '\n')
    print('examples written')
