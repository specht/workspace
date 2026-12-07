"""Writes src/content/poisson-image-editing/tasks.yaml: the code tasks in
JavaScript with variants in Ruby, Python and Dart, their expected values
computed by stufen/poisson.py, and task-examples.yaml. The cases are written
once as small trees (calls, variables, lists) and turned into each language.

The checks compare numbers exactly (Dart within 1e-9). So the cases use whole
numbers away from the border, where one or two sweeps give multiples of a
power of 1/4, exact in any order of adding; after a whole solve only rounded
values. fill, clone and the rest must give the same pixels with omega 1 and
with OMEGA, and in the stage without omega (asserted below), so that their
checks pass before and after the chapter on over-relaxation.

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
import poisson as Q  # noqa: E402


def module(name):
    spec = importlib.util.spec_from_file_location(name.replace('-', '_'), os.path.join(STUFEN, f'{name}.py'))
    m = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(m)
    return m


LANGS = ['javascript', 'ruby', 'python', 'dart']
EXT = {'javascript': 'js', 'ruby': 'rb', 'python': 'py', 'dart': 'dart'}
CAMEL = {'mixed_guidance': 'mixedGuidance', 'clone_mixed': 'cloneMixed'}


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


class Round:                # a number rounded to a whole number
    def __init__(self, of):
        self.of = of


class Grid:                 # a channel of whole numbers as floats
    FORMULAS = ['(x * 7 + y * 13) % 20', '(x * 5 + y * 3) % 11']

    def __init__(self, width, height, k=0):
        self.width, self.height, self.k = width, height, k


class Sample:               # a small picture, 10 rows of 12 colours or smaller
    FORMULAS = ['[(x * 37 + y * 11) % 256, (x * y * 7) % 256, (x + 3 * y) * 9 % 256]',
                '[(x * y * 3) % 256, (x * 29 + y * 7) % 256, 200 - x * 9 - y * 5]']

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
    if isinstance(v, Round):
        x = lit(v.of, lang)
        return {'python': f'round({x})', 'ruby': f'{x}.round', 'javascript': f'Math.round({x})', 'dart': f'{x}.round()'}[lang]
    if isinstance(v, Grid):
        f, w, h = Grid.FORMULAS[v.k], v.width, v.height
        return {'python': f'[[float({f}) for x in range({w})] for y in range({h})]',
                'ruby': f'Array.new({h}) {{ |y| Array.new({w}) {{ |x| ({f}).to_f }} }}',
                'javascript': f'Array.from({{ length: {h} }}, (_, y) => Array.from({{ length: {w} }}, (_, x) => {f}))',
                'dart': f'List.generate({h}, (y) => List.generate({w}, (x) => ({f}).toDouble()))'}[lang]
    if isinstance(v, Sample):
        f, w, h = Sample.FORMULAS[v.k], v.width, v.height
        return {'python': f'[[{f} for x in range({w})] for y in range({h})]',
                'ruby': f'Array.new({h}) {{ |y| Array.new({w}) {{ |x| {f} }} }}',
                'javascript': f'Array.from({{ length: {h} }}, (_, y) => Array.from({{ length: {w} }}, (_, x) => {f}))',
                'dart': f'List.generate({h}, (y) => List.generate({w}, (x) => {f}))'}[lang]
    if isinstance(v, list):
        return '[' + ', '.join(lit(x, lang) for x in v) + ']'
    if isinstance(v, float) and lang == 'javascript' and v == int(v):
        return repr(int(v))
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


F, M, S, T, R = Var('f'), Var('m'), Var('s'), Var('t'), Var('r')
LF = Let('f', Grid(6, 5))
LM = Let('m', Call('box', 6, 5, 1, 1, 4, 3))
Z65 = Call('grid', 6, 5, 0.0)
LF7 = Let('f', Grid(7, 6))
LM7 = Let('m', Call('box', 7, 6, 1, 1, 5, 4))
Z76 = Call('grid', 7, 6, 0.0)
LS, LT = Let('s', Sample(0)), Let('t', Sample(1))
# masks where every checked value lies at least 0.1 from a half for every
# omega from 1 to 1.95 (searched), so that rounding cannot tip
BOX = Call('box', 12, 10, 1, 1, 5, 5)
BOX_MIXED = Call('box', 12, 10, 1, 3, 6, 7)
BOX_GREY = Call('box', 12, 10, 4, 1, 7, 3)
LS7 = Let('s', Sample(0, 7, 7))
CODE = {
    'nachbarn': [[Call('neighbors', 2, 3, 5, 6)],
                 [Call('neighbors', 0, 0, 5, 6)],
                 [Call('neighbors', 4, 5, 5, 6)],
                 [Call('neighbors', 0, 2, 1, 4)]],
    'durchgang': [[LF, LM, Call('sweep', F, M, Z65), At(F, 1)],
                  [LF, LM, Call('sweep', F, M, Z65), At(F, 3)],
                  [LF, LM, Call('sweep', F, M, Z65)],
                  [LF, LM, Call('sweep', F, M, Z65), At(F, 0)],
                  [LF, LM, Call('sweep', F, M, Call('grid', 6, 5, 2.0)), At(F, 2)],
                  [LF, Call('sweep', F, Call('box', 6, 5, 0, 2, 0, 2), Z65), At(F, 2)]],
    'loesen': [[LF, Call('solve', F, Call('box', 6, 5, 2, 2, 2, 2), Z65)],
               [LF7, LM7, Call('solve', F, M, Z76)],
               [LF7, LM7, Call('solve', F, M, Z76), Round(At(At(F, 2), 3))],
               [LF7, LM7, Call('solve', F, M, Z76), Round(At(At(F, 4), 1))],
               [LF7, LM7, Call('solve', F, M, Call('grid', 7, 6, 3.0)), Round(At(At(F, 2), 2))]],
    'fuellen': [[LS, Let('r', Call('fill', S, BOX)), [Size(R), Size(At(R, 0))]],
                [LS, Let('r', Call('fill', S, BOX)), At(R, 2)],
                [LS, Let('r', Call('fill', S, BOX)), At(R, 4)],
                [LS, Let('r', Call('fill', S, BOX)), At(R, 7)]],
    'laplace': [[Call('laplacian', Grid(6, 5), 2, 2)],
                [Call('laplacian', Grid(6, 5), 0, 0)],
                [Call('laplacian', Grid(6, 5), 5, 4)],
                [Call('laplacian', Grid(6, 5), 3, 0)]],
    'klonen': [[LS, LT, Let('r', Call('clone', S, T, BOX)), At(R, 2)],
               [LS, LT, Let('r', Call('clone', S, T, BOX)), At(R, 4)],
               [LS, LT, Let('r', Call('clone', S, T, BOX)), At(R, 7)]],
    'relaxation': [[LF, LM, Call('sweep', F, M, Z65, 1.5), At(F, 1)],
                   [LF, LM, Call('sweep', F, M, Z65, 1.5), At(F, 3)],
                   [LF, LM, Call('sweep', F, M, Z65, 1.5)],
                   [LF7, LM7, Call('solve', F, M, Z76, 1.5)],
                   [LF7, LM7, Call('solve', F, M, Z76, 1.5), Round(At(At(F, 2), 3))]],
    'gemischt': [[Call('mixed_guidance', Grid(6, 5, 0), Grid(6, 5, 1), 2, 2)],
                 [Call('mixed_guidance', Grid(6, 5, 0), Grid(6, 5, 1), 3, 1)],
                 [Call('mixed_guidance', Grid(6, 5, 0), Grid(6, 5, 1), 0, 4)],
                 [Call('mixed_guidance', Grid(6, 5, 1), Grid(6, 5, 1), 4, 2)],
                 [LS, LT, Let('r', Call('clone_mixed', S, T, BOX_MIXED)), At(R, 5)],
                 [LS, LT, Let('r', Call('clone_mixed', S, T, BOX_MIXED)), At(R, 6)]],
    'entfaerben': [[LS, Let('r', Call('decolor', S, BOX_GREY)), At(R, 6)],
                   [LS, Let('r', Call('decolor', S, BOX_GREY)), At(R, 1)],
                   [LS, Let('r', Call('decolor', S, BOX_GREY)), At(R, 3)]],
    'kacheln': [[LS7, Let('r', Call('tileable', S)), [Size(R), Size(At(R, 0))]],
                [LS7, Let('r', Call('tileable', S)), At(R, 0)],
                [LS7, Let('r', Call('tileable', S)), At(R, 1)],
                [LS7, Let('r', Call('tileable', S)), At(R, 5)]],
}

# --- what must hold for the cases --------------------------------------------
# rounded values lie far from a half, so no order of adding can tip them
for tid, cases in CODE.items():
    for steps in cases:
        if isinstance(steps[-1], Round):
            v = evaluate(steps[:-1] + [steps[-1].of])
            assert abs(v - int(v) - 0.5) > 0.05, (tid, v)
# the pixels are the same with omega 1, with OMEGA and in the stages without
# omega, so that a task stays solved after the chapter on over-relaxation
PICTURE_TASKS = ['fuellen', 'klonen', 'gemischt', 'entfaerben', 'kacheln']
expected = {t: [evaluate(c) for c in CODE[t]] for t in CODE}
best = Q.OMEGA
Q.OMEGA = 1.0
for t in PICTURE_TASKS:
    assert [evaluate(c) for c in CODE[t]] == expected[t], ('omega 1', t)
Q.OMEGA = best
plain = module('poisson-clone')
for t in ['nachbarn', 'durchgang', 'loesen', 'fuellen', 'laplace', 'klonen']:
    assert [evaluate(c, plain) for c in CODE[t]] == expected[t], ('stage without omega', t)
# over-relaxation saves sweeps in the check
assert expected['relaxation'][3] < expected['loesen'][1], (expected['relaxation'][3], expected['loesen'][1])
# outside the mask nothing changes
assert expected['klonen'][2] == evaluate([LS, At(S, 7)])

SAY = {
    ('nachbarn', 1): 'In der Ecke links oben gibt es nur den Nachbarn rechts und den darunter.',
    ('nachbarn', 3): 'Ein Bild, das nur eine Spalte breit ist, hat links und rechts keine Nachbarn.',
    ('durchgang', 1): 'Die Pixel weiter unten rechnen schon mit den neuen Werten der Zeilen darüber.',
    ('durchgang', 2): 'Gib zurück, um wie viel sich das Pixel geändert hat, das sich am meisten geändert hat.',
    ('durchgang', 3): 'Pixel außerhalb der Maske bleiben, wie sie sind.',
    ('durchgang', 4): 'Zur Summe der Nachbarn kommt `b[y][x]`, bevor du teilst.',
    ('durchgang', 5): 'Am Rand des Bildes hat ein Pixel nur drei Nachbarn: Teil durch drei.',
    ('loesen', 0): 'Ein einzelnes Pixel steht nach dem ersten Durchgang fest; der zweite ändert nichts mehr.',
    ('fuellen', 0): 'Das Bild hat danach dieselbe Größe wie vorher.',
    ('fuellen', 3): 'Außerhalb der Maske bleibt das Bild, wie es ist.',
    ('laplace', 1): 'In der Ecke hat das Pixel nur zwei Nachbarn.',
    ('klonen', 2): 'Außerhalb der Maske bleibt `dest`, wie es ist.',
    ('relaxation', 2): 'Mit `omega` 1.5 geht jedes Pixel anderthalbmal so weit wie ohne.',
    ('relaxation', 3): 'Mit `omega` 1.5 braucht es weniger Durchgänge als mit 1.',
    ('gemischt', 3): 'Sind `fs` und `g` gleich, ist es dasselbe wie `laplacian`.',
    ('entfaerben', 0): 'Außerhalb der Maske ist das Bild grau: dort gilt `grey(picture)`.',
    ('kacheln', 0): 'Ohne die letzte Zeile und die letzte Spalte ist das Bild eine Zeile niedriger und eine Spalte schmaler.',
    ('kacheln', 1): 'Die oberste Zeile ist der Mittelwert der obersten und der untersten Zeile des Bildes.',
}

FILE = 'poisson/poisson.{ext}'
PROMPT = {
    'nachbarn': ('Schreib in `{f}` die Funktion `neighbors(x, y, width, height)`:\n'
                 'die Nachbarn \\\\(N_p\\\\) des Pixels in Spalte `x` und Zeile `y` eines Bildes\n'
                 'mit `width` Spalten und `height` Zeilen, jeden als `[x, y]`, in der\n'
                 'Reihenfolge links, rechts, oben, unten. Nachbarn außerhalb des Bildes\n'
                 'fallen weg.'),
    'durchgang': ('Schreib `sweep(f, mask, b)`, einen Durchgang durch Gleichung (7):\n'
                  'Geh die Pixel Zeile für Zeile durch, jede Zeile von links nach rechts.\n'
                  'Jedes Pixel mit `mask[y][x]` bekommt einen neuen Wert: `b[y][x]` plus\n'
                  'die Werte seiner Nachbarn in `f`, geteilt durch die Zahl der Nachbarn.\n'
                  'Schreib ihn gleich in `f`, so dass die Pixel danach schon mit ihm\n'
                  'rechnen. Gib zurück, um wie viel sich das Pixel geändert hat, das sich\n'
                  'am meisten geändert hat.'),
    'loesen': ('Schreib `solve(f, mask, b)`: Ruf `sweep` so lange auf, bis die größte\n'
               'Änderung eines Durchgangs kleiner ist als `{LIMIT}`, aber höchstens\n'
               '`{MAX_SWEEPS}`-mal. Gib zurück, wie viele Durchgänge es waren.'),
    'fuellen': ('Schreib `fill(picture, mask)`, das Loch gefüllt mit der Membran aus\n'
                'Gleichung (2): Für jeden der drei Kanäle mach mit `channel` einen Kanal\n'
                'aus dem Bild und löse ihn mit `solve`, mit einem `b` voller Nullen aus\n'
                '`grid`. Setz die drei Kanäle mit `combine` wieder zu einem Bild\n'
                'zusammen. Danach: {run_moon}'),
    'laplace': ('Schreib `laplacian(g, x, y)`: die Summe von \\\\(g_p - g_q\\\\) über alle\n'
                'Nachbarn \\\\(q\\\\) des Pixels \\\\(p\\\\) in Spalte `x` und Zeile `y`. Das ist\n'
                'die rechte Seite von Gleichung (7), wenn die Führung aus der Quelle `g`\n'
                'kommt, mit \\\\(v_{{pq}} = g_p - g_q\\\\) aus Gleichung (11).'),
    'klonen': ('Schreib `clone(dest, src, mask)`, Seamless Cloning nach Gleichung\n'
               '(10): wie `fill`, aber für jeden Kanal ist `b[y][x]` in jedem Pixel der\n'
               'Maske `laplacian` des Kanals von `src`, außerhalb 0. `f` beginnt als\n'
               'Kanal von `dest`. Danach: {run_water}'),
    'relaxation': ('Gib `sweep` und `solve` einen vierten Parameter `omega`, der 1 ist,\n'
                   'wenn man ihn weglässt. `sweep` nimmt den neuen Wert nicht mehr direkt,\n'
                   'sondern geht das `omega`-Fache des Schritts dorthin:\n'
                   '`f[y][x] + omega * (neu - f[y][x])`. `solve` gibt `omega` an `sweep`\n'
                   'weiter, und `fill` und `clone` geben `{OMEGA}` an `solve`.'),
    'gemischt': ('Schreib `{mixed_guidance}(fs, g, x, y)` nach Gleichung (13): wie\n'
                 '`laplacian`, aber für jeden Nachbarn \\\\(q\\\\) zählt \\\\(f^\\ast _p - f^\\ast _q\\\\) aus `fs`,\n'
                 'wenn sein Betrag größer ist als der von \\\\(g_p - g_q\\\\), sonst\n'
                 '\\\\(g_p - g_q\\\\). Dann\n'
                 'schreib `{clone_mixed}(dest, src, mask)` wie `clone`, mit\n'
                 '`{mixed_guidance}` des Kanals von `dest` und des Kanals von `src`.\n'
                 'Danach: {run_mixed}'),
    'entfaerben': ('Schreib `decolor(picture, mask)` wie in Figure 11: alles grau bis auf\n'
                   'das, was in der Maske liegt. Das Ziel \\\\(f^\\ast \\\\) ist das Bild in Graustufen\n'
                   '(`grey`), die Quelle das Bild selbst. Danach: {run_decolor}'),
    'kacheln': ('Schreib `tileable(picture)` nach »Seamless tiling« in Abschnitt 4. Die\n'
                'Maske ist alles außer dem Rand, die Quelle `g` das Bild selbst. Am Rand\n'
                'ist \\\\(f^\\ast \\\\) oben und unten der Mittelwert der obersten und der untersten\n'
                'Zeile von `g`, links und rechts der Mittelwert der linken und der\n'
                'rechten Spalte, und die vier Ecken bekommen den Mittelwert aller vier\n'
                'Ecken. Gib das Ergebnis ohne seine letzte Zeile und seine letzte Spalte\n'
                'zurück. Danach: {run_tile}'),
}
HINTS = {
    'nachbarn': ['''Die vier möglichen Nachbarn sind `[x - 1, y]`, `[x + 1, y]`, `[x, y - 1]` und
`[x, y + 1]`. Ein Nachbar zählt, wenn seine Spalte von 0 bis `width - 1` und
seine Zeile von 0 bis `height - 1` reicht.'''],
    'durchgang': ['''Zwei Schleifen, `y` außen, `x` innen. Pixel, bei denen `mask[y][x]` falsch
ist, überspringst du. Merk dir den alten Wert, bevor du den neuen
hineinschreibst: Die Änderung ist der Betrag ihres Unterschieds.''',
                  '''Mit `neighbors(x, y, width, height)` bekommst du die Nachbarn; `f[qy][qx]`
ist der Wert des Nachbarn in Spalte `qx` und Zeile `qy`.'''],
    'loesen': ['''Ein Zähler, der bei 0 beginnt, und eine Schleife, solange er kleiner ist als
`{MAX_SWEEPS}`: Zähler erhöhen, `sweep` aufrufen, aufhören, wenn das Ergebnis
kleiner ist als `{LIMIT}`.'''],
    'fuellen': ['''`grid(width, height, 0.0)` legt das `b` voller Nullen an. Die Breite eines
Bildes ist die Länge seiner ersten Zeile.'''],
    'laplace': ['''Das ist die Zahl der Nachbarn mal `g[y][x]`, minus die Werte aller
Nachbarn.'''],
    'klonen': ['''Für jeden Kanal `c`: `f = channel(dest, c)`, `g = channel(src, c)`, dann ein
`b` mit `laplacian(g, x, y)` in der Maske und 0 außerhalb, dann
`solve(f, mask, b)`.'''],
    'relaxation': ['''Einen Standardwert schreibst du in Python `omega=1.0`, in Ruby `omega = 1.0`,
in JS `omega = 1` und in Dart als optionalen Parameter in eckigen Klammern,
`[double omega = 1]`.''',
                   '''Die Änderung, die `sweep` zurückgibt, ist der Unterschied zwischen dem alten
und dem Wert, der jetzt wirklich in `f` steht.'''],
    'gemischt': ['''Für jeden Nachbarn: `d = fs[y][x] - fs[qy][qx]` und `s = g[y][x] - g[qy][qx]`.
Zur Summe kommt `d`, wenn der Betrag von `d` größer ist, sonst `s`.''',
                 '''`{clone_mixed}` braucht den Kanal von `dest` zweimal: als `f`, das sich beim
Lösen ändert, und als `fs` für `{mixed_guidance}`. Rechne `b` aus, bevor du
`solve` aufrufst; dann ist `f` noch das ursprüngliche Ziel.'''],
    'entfaerben': ['''Das ist eine Zeile: `clone` mit dem grauen Bild als `dest`.'''],
    'kacheln': ['''`box(width, height, 1, 1, width - 2, height - 2)` ist alles außer dem Rand.
Für jeden Kanal: `g` und `f` sind beide `channel(picture, c)`; dann änderst du
in `f` die Ränder, rechnest `b` mit `laplacian` von `g` und löst.''',
                '''`f[0][x]` und `f[height - 1][x]` bekommen beide `(g[0][x] + g[height - 1][x]) / 2`,
`f[y][0]` und `f[y][width - 1]` beide `(g[y][0] + g[y][width - 1]) / 2`. Die
Ecken setzt du zuletzt.'''],
}
RUN = {
    'javascript': 'Wähl in `index.html` »{scene}«.',
    'ruby': 'Führ `ruby run.rb {scene}` aus und öffne `result.png`.',
    'python': 'Führ `python3 run.py {scene}` aus und öffne `result.png`.',
    'dart': 'Führ `dart run run.dart {scene}` aus und öffne `result.png`.',
}


def fmt(text, lang):
    kw = {'f': FILE.format(ext=EXT[lang])}
    for n in CAMEL:
        kw[n] = fname(n, lang)
    kw['LIMIT'], kw['MAX_SWEEPS'], kw['OMEGA'] = (('limit', 'maxSweeps', 'sorOmega') if lang == 'dart'
                                                  else ('LIMIT', 'MAX_SWEEPS', 'OMEGA'))
    for scene in ('moon', 'water', 'mixed', 'decolor', 'tile'):
        kw[f'run_{scene}'] = RUN[lang].format(scene=scene)
    text = text.format(**kw)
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
    title: Ein Ballon im Abendhimmel
    prediction: true
    prompt: |
      Du willst den Ballon aus einem Foto mit blauem Himmel in ein Foto mit
      einem Himmel im Abendlicht setzen, ohne ihn genau auszuschneiden. Wie
      wird das am ehesten so, dass man keinen Rand sieht?
    check:
      type: choice
      options:
        - Nicht die Farben übernehmen, sondern nur, wie sie sich von Pixel zu Pixel ändern, und am Rand die Farben des Abendhimmels behalten
        - Den Ballon mit einem Rand aus seinem blauen Himmel hineinkopieren und den Rand weichzeichnen
        - Den Ballon hineinkopieren und alle seine Farben etwas röter machen
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Dann sieht man einen verwaschenen blauen Hof um den Ballon. Der Himmel im Foto ist ein anderer.
      - when: { picked: 2 }
        say: Der Abendhimmel ist nicht überall gleich rot. Wo er heller oder dunkler ist, passt eine feste Änderung nicht.
'''
RAW['warum'] = '''  - id: warum
    title: Warum der Laplace-Operator?
    prompt: |
      Lies die Introduction. Pérez, Gangnet und Blake nennen zwei Gründe für
      die Poisson-Gleichung. Welche Aussage steht dort?
    check:
      type: choice
      options:
        - Langsame Änderungen der Helligkeit fallen kaum auf, und eine Funktion ist durch ihre Werte am Rand und ihren Laplace-Operator innen eindeutig bestimmt
        - Der Laplace-Operator ist schneller zu berechnen als der Gradient
        - Die Poisson-Gleichung hat man für Bilder erfunden
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Von der Geschwindigkeit des Laplace-Operators steht dort nichts. Lies die beiden Absätze nach »The motivation is twofold«.
      - when: { picked: 2 }
        say: Die Poisson-Gleichung ist viel älter. In der Computer Vision, schreiben sie, wird sie schon lange benutzt.
'''
RAW['membran'] = '''  - id: membran
    title: Die Eisscholle
    prediction: true
    prompt: |
      Mit `fill` verschwindet der Mond aus dem blauen Himmel. Jetzt soll eine
      Eisscholle aus dem See verschwinden, in dem sich Wolken und Berge
      spiegeln. Was wirst du sehen?
    check:
      type: choice
      options:
        - Einen verschwommenen Fleck, in dem die Spiegelungen aufhören
        - Das Wasser, als hätte es die Scholle nie gegeben
        - Ein schwarzes Loch
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Die Membran weiß nur, welche Farben am Rand liegen. Wie die Spiegelungen innen weitergehen, kann sie nicht wissen.
      - when: { picked: 2 }
        say: Die Pixel innen beginnen mit den Farben der Scholle und werden Durchgang für Durchgang zu Mittelwerten ihrer Nachbarn. Schwarz wird dabei nichts.
'''
RAW['farbe'] = '''  - id: farbe
    title: Welche Farbe?
    prediction: true
    prompt: |
      Der Ballon ist lila, sein Himmel tiefblau. Du setzt ihn mit `clone` in
      den Himmel über dem See, der im Abendlicht rosa und orange ist. Wie
      sieht der Ballon danach aus?
    check:
      type: choice
      options:
        - Röter und heller als im Foto, im Licht des Abendhimmels
        - Genau wie im Foto, nur ohne Rand
        - Blau wie sein alter Himmel
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: '`clone` übernimmt nur die Unterschiede zwischen Nachbarn. Die Farben selbst kommen vom Rand, und der liegt im Abendhimmel.'
      - when: { picked: 2 }
        say: Der blaue Himmel liegt außerhalb der Maske und verschwindet; am Rand gilt der neue Himmel.
'''
RAW['omega'] = '''  - id: omega
    title: Wie weit?
    prompt: |
      Lass `solve` vor dem Ende ausgeben, wie viele Durchgänge es gebraucht
      hat, und setz den Ballon mit `OMEGA` (in Dart `sorOmega`) 1.0, 1.5, 1.8,
      1.9 und 1.95 in den Himmel. Was fällt dir an den Zahlen auf, und was
      passiert mit 2.1?
    check:
      type: reflection
      min_words: 25
    sentence_starters: ["Mit 1.0", "Am wenigsten", "Mit 2.1"]
    examples:
      - |
        Mit 1.0 braucht jeder Kanal einige hundert Durchgänge, der erste fast
        tausend. Am wenigsten sind es mit 1.9, gut hundert; mit 1.95 sind es
        wieder mehr. Mit 2.1 hört es nicht auf, bis die 5000 Durchgänge um
        sind, und das Bild ist kaputt, weil jeder Schritt über das Ziel
        hinausschießt und die Fehler wachsen.
      - |
        Mit 1.0 dauert es in Python fast acht Sekunden. Am wenigsten
        Durchgänge braucht 1.9, etwa zehnmal weniger. Mit 2.1 wird es immer
        schlimmer statt besser, die Werte springen hin und her.
'''
RAW['text-vorhersage'] = '''  - id: text-vorhersage
    title: Text auf der Mauer
    prediction: true
    prompt: |
      In `text.png` steht ein Wort auf hellem Papier. Du setzt das Rechteck um
      das Wort mit `clone` auf die Mauer. Was wirst du sehen?
    check:
      type: choice
      options:
        - Das Wort auf einem verwaschenen Fleck, in dem die Ziegel und Fugen fehlen
        - Das Wort direkt auf den Ziegeln, wie aufgemalt
        - Das Papier mit dem Wort, mit einem Rand
      correct: 0
    feedback:
      - when: { picked: 1 }
        say: Im Rechteck übernimmt `clone` die Unterschiede aus `text.png`, und dort ist das Papier glatt. Die Fugen der Mauer kommen darin nicht vor.
      - when: { picked: 2 }
        say: Einen Rand gibt es nicht, der Rand des Rechtecks hat die Farben der Mauer. Aber innen fehlt etwas.
'''
RAW['schweigt'] = '''  - id: schweigt
    title: Über 255
    prompt: |
      `combine` begrenzt jeden Wert auf 0 bis 255. Wie kann beim Lösen ein
      Wert über 255 oder unter 0 herauskommen, obwohl `dest` und `src` nur
      Werte von 0 bis 255 haben? Denk an einen hellen Ballon vor einem
      dunklen Himmel, den du in einen hellen Himmel setzt.
    check:
      type: reflection
      min_words: 25
    sentence_starters: ["Der Ballon ist", "Am Rand", "Deshalb"]
    examples:
      - |
        Der Ballon ist viel heller als sein dunkler Himmel, und `clone`
        übernimmt diesen Unterschied. Am Rand muss das Ergebnis aber so hell
        sein wie der neue, helle Himmel. Deshalb liegt der Ballon noch einmal
        um den ganzen Unterschied darüber, und das kann über 255 gehen.
      - |
        Der Ballon ist um 150 heller als sein Himmel. Am Rand beginnt das
        Ergebnis beim neuen Himmel, der schon 200 hat. Deshalb kommt innen
        etwa 350 heraus, was es als Farbe nicht gibt, und `combine` macht
        255 daraus. Das Paper sagt dazu nichts.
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
        Das Problem war, dass man beim Einfügen eines Ausschnitts in ein
        anderes Bild den Rand sieht, wenn man nicht sehr genau ausschneidet.
        Die Idee von Pérez, Gangnet und Blake ist, nicht die Farben zu
        übernehmen, sondern nur ihre Unterschiede, und am Rand die Farben
        des Ziels festzuhalten; das ist eine Poisson-Gleichung. Dabei kommt
        heraus, dass der Ballon ohne Rand im Abendhimmel hängt und sogar
        dessen Licht annimmt. Eine Grenze ist, dass sich auch Farben ändern,
        die man behalten will, wie beim roten Ballon.
      - |
        Das Problem war, Teile eines Bildes zu ändern oder einzufügen, ohne
        dass man eine Naht sieht. Die Idee von Pérez, Gangnet und Blake ist,
        das Innere aus den Werten am Rand und einer Führung zu berechnen,
        mit einem Gleichungssystem, das Gauss-Seidel löst. Dabei kommt
        heraus, dass dieselbe Rechnung einfügt, entfärbt und Kacheln macht.
        Eine Grenze ist, dass es in Python mit ω = 1 viel zu lange dauert.
'''
RAW['rot'] = '''  - id: rot
    title: Der rote Ballon
    prompt: |
      Ruf `decolor` mit dem Foto des Ballons auf, `balloon.png`, und der Maske
      `ellipse(224, 175, 85, 106, 52, 54)` (in Ruby, Python und Dart musst du
      dafür `run` um eine Zeile ergänzen, in JS die Datei `viewer.js`). Der
      Ballon ist danach rot statt lila. Erklär, warum.
    check:
      type: reflection
      min_words: 25
    sentence_starters: ["Am Rand der Maske", "Der Himmel ist", "Deshalb"]
    examples:
      - |
        Am Rand der Maske muss das Ergebnis grau sein wie der graue Himmel.
        Der Himmel ist aber im Foto tiefblau, mit viel Blau und fast keinem
        Rot. Deshalb kommt im ganzen Inneren Rot dazu und Blau weg, damit es
        am Rand grau wird, und aus Lila wird Rot.
      - |
        Am Rand der Maske gilt das graue Bild. Der Himmel ist blau, sein Grau
        hat mehr Rot und weniger Blau als er. Deshalb verschiebt `clone` die
        Farben des ganzen Ballons um diesen Unterschied. Bei der Telefonzelle
        ist die Straße fast grau, da ändert sich wenig.
'''
RAW['eigene'] = '''  - id: eigene
    title: Eine eigene Montage
    extra: true
    prompt: |
      Mach zwei Fotos, eines mit etwas, das du einfügen willst (dein Mäppchen,
      eine Tasse, ein Schild), und eines, in das es soll. Verkleinere beide auf
      etwa 300 Pixel Breite, speichere sie als PNG und setz das eine mit
      `clone` oder `{clone_mixed}` ins andere; dafür ergänzt du `run` um eine
      Szene. Beschreib, was du genommen hast, wie du die Maske gewählt hast
      und was gut und was nicht gut aussieht.
    check:
      type: reflection
      min_words: 25
    sentence_starters: ["Ich habe", "Die Maske", "Gut aussieht", "Nicht gut"]
    examples:
      - |
        Ich habe meine Tasse vom Schreibtisch in ein Foto vom Schulhof
        gesetzt. Die Maske ist eine Ellipse, etwas größer als die Tasse. Gut
        aussieht, dass man keinen Rand sieht. Nicht gut ist, dass die Tasse
        grau wurde, weil der Schulhof grau ist.
      - |
        Ich habe ein Schild mit meinem Namen auf eine Holztür gesetzt, mit
        dem gemischten Verfahren. Die Maske ist ein Rechteck um den Text.
        Gut aussieht, dass die Maserung durch die Buchstaben läuft. Nicht gut
        ist, dass der Text dunkler ist als auf dem Papier.
'''

ORDER = ['vorhersage', 'warum', ('nachbarn', 'Die Nachbarn'), ('durchgang', 'Ein Durchgang'),
         ('loesen', 'Bis sich nichts mehr ändert'), ('fuellen', 'Das Loch füllen'), 'membran',
         ('laplace', 'Die Unterschiede der Quelle'), 'farbe', ('klonen', 'Nahtlos einfügen'),
         ('relaxation', 'Überrelaxation'), 'omega', 'text-vorhersage', ('gemischt', 'Gemischte Gradienten'),
         ('entfaerben', 'Grau bis auf eins'), ('kacheln', 'Eine Kachel'), 'schweigt', 'steckbrief', 'rot',
         'eigene']

if __name__ == '__main__':
    out = ['# Aufgaben zu »Poisson Image Editing« (Journal Club 7: Pérez, Gangnet und Blake 2003).',
           '# Erzeugt von bilder/make_tasks.py; die Texte dort ändern, nicht hier.',
           'format: 1', 'activity: poisson-image-editing', 'tasks:']
    for item in ORDER:
        if isinstance(item, tuple):
            out.append(code_task(*item))
        elif item == 'eigene':
            out.append(RAW[item].replace('`{clone_mixed}`', '`clone_mixed` (in JS und Dart `cloneMixed`)'))
        else:
            out.append(RAW[item])
    open(os.path.join(os.path.dirname(HERE), 'tasks.yaml'), 'w').write('\n'.join(out))
    print('tasks:', len(ORDER))

    # task-examples.yaml: the solution passes, the starter fails; the stages
    # tell the steps apart
    EXTRA = {  # task: (stages that pass, stages that fail)
        'nachbarn': (['poisson-fill'], []),
        'durchgang': (['poisson-fill'], []),
        'loesen': (['poisson-fill'], []),
        'fuellen': (['poisson-fill', 'poisson-clone'], []),
        'laplace': (['poisson-clone'], ['poisson-fill']),
        'klonen': (['poisson-clone'], ['poisson-fill']),
        'relaxation': ([], ['poisson-clone']),
        'gemischt': ([], ['poisson-clone']),
        'entfaerben': ([], ['poisson-clone']),
        'kacheln': ([], ['poisson-clone']),
    }

    def files(lang, src):
        return f'{{ {FILE.format(ext=EXT[lang])}: {src} }}'

    ex = ['# Beispiele für die Prüfungen von »Poisson Image Editing«: Die Lösung in',
          '# stufen/ muss jede Prüfung bestehen, die Dateien vom Anfang',
          '# (src/static/poisson-image-editing) keine. Erzeugt von bilder/make_tasks.py.',
          'format: 1', 'activity: poisson-image-editing', 'examples:']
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
            for src in [f'stufen/poisson.{e}'] + [f'stufen/{g}.{e}' for g in good]:
                ex.append(f'{pre}  - files: {files(lang, src)}')
            ex.append(f'{pre}fail:')
            for src in [f'../../static/poisson-image-editing/poisson.{e}'] + [f'stufen/{b}.{e}' for b in bad]:
                ex.append(f'{pre}  - files: {files(lang, src)}')
    open(os.path.join(os.path.dirname(HERE), 'task-examples.yaml'), 'w').write('\n'.join(ex) + '\n')
    print('examples written')
