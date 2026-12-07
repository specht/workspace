#!/usr/bin/env python3
"""Writes the starter files of »Poisson Image Editing« (src/static/
poisson-image-editing/poisson.{py,rb,js,dart}) from the finished ones in
stufen/: everything before »Ab hier schreibst du« as it is (the channels,
the masks, grey, the constants), then the functions students write as empty
stubs. Also the stages for teachers in stufen/: poisson-fill (up to fill, the
membrane) and poisson-clone (up to clone), both still without over-relaxation
(sweep and solve without omega), the rest as stubs.

    src/content/poisson-image-editing/bilder/starter.py
"""
import os

HERE = os.path.dirname(os.path.abspath(__file__))
STUFEN = os.path.join(os.path.dirname(HERE), 'stufen')
OUT = os.path.join(HERE, '..', '..', '..', 'static', 'poisson-image-editing')
MARK = 'Ab hier schreibst du.'

# name, parameters, Dart signature (the stubs start without omega)
STUBS = [
    ('neighbors', 'x, y, width, height', 'List<List<int>> neighbors(int x, int y, int width, int height)'),
    ('sweep', 'f, mask, b', 'double sweep(Channel f, Mask mask, Channel b)'),
    ('solve', 'f, mask, b', 'int solve(Channel f, Mask mask, Channel b)'),
    ('fill', 'picture, mask', 'Picture fill(Picture picture, Mask mask)'),
    ('laplacian', 'g, x, y', 'double laplacian(Channel g, int x, int y)'),
    ('clone', 'dest, src, mask', 'Picture clone(Picture dest, Picture src, Mask mask)'),
    ('mixed_guidance', 'fs, g, x, y', 'double mixedGuidance(Channel fs, Channel g, int x, int y)'),
    ('clone_mixed', 'dest, src, mask', 'Picture cloneMixed(Picture dest, Picture src, Mask mask)'),
    ('decolor', 'picture, mask', 'Picture decolor(Picture picture, Mask mask)'),
    ('tileable', 'picture', 'Picture tileable(Picture picture)'),
]

# sweep and solve before the chapter on over-relaxation
PLAIN = {
    'py': [('def sweep(f, mask, b, omega=1.0):', 'def sweep(f, mask, b):'),
           ('new = f[y][x] + omega * (total / len(n) - f[y][x])', 'new = total / len(n)'),
           ('def solve(f, mask, b, omega=1.0):', 'def solve(f, mask, b):'),
           ('sweep(f, mask, b, omega)', 'sweep(f, mask, b)'), (', OMEGA)', ')')],
    'rb': [('def sweep(f, mask, b, omega = 1.0)', 'def sweep(f, mask, b)'),
           ('new = f[y][x] + omega * (total / n.size - f[y][x])', 'new = total / n.size'),
           ('def solve(f, mask, b, omega = 1.0)', 'def solve(f, mask, b)'),
           ('sweep(f, mask, b, omega)', 'sweep(f, mask, b)'), (', OMEGA)', ')')],
    'js': [('function sweep(f, mask, b, omega = 1)', 'function sweep(f, mask, b)'),
           ('const value = f[y][x] + omega * (total / n.length - f[y][x]);', 'const value = total / n.length;'),
           ('function solve(f, mask, b, omega = 1)', 'function solve(f, mask, b)'),
           ('sweep(f, mask, b, omega)', 'sweep(f, mask, b)'), (', OMEGA)', ')')],
    'dart': [('double sweep(Channel f, Mask mask, Channel b, [double omega = 1])', 'double sweep(Channel f, Mask mask, Channel b)'),
             ('final value = f[y][x] + omega * (total / n.length - f[y][x]);', 'final value = total / n.length;'),
             ('int solve(Channel f, Mask mask, Channel b, [double omega = 1])', 'int solve(Channel f, Mask mask, Channel b)'),
             ('sweep(f, mask, b, omega)', 'sweep(f, mask, b)'), (', sorOmega)', ')')],
}
STAGES = {  # file: the functions already written, with or without omega
    None: ([], False),
    'poisson-fill': (['neighbors', 'sweep', 'solve', 'fill'], True),
    'poisson-clone': (['neighbors', 'sweep', 'solve', 'fill', 'laplacian', 'clone'], True),
}


def camel(name):
    head, *rest = name.split('_')
    return head + ''.join(w.capitalize() for w in rest)


def stub(ext, name, params, dart):
    if ext == 'py':
        return f'def {name}({params}):\n    pass\n'
    if ext == 'rb':
        return f'def {name}({params})\nend\n'
    if ext == 'js':
        return f'function {camel(name)}({params}) {{\n}}\n'
    return f'{dart} {{\n  throw UnimplementedError();\n}}\n'


def definition(ext, name, dart):
    if ext in ('py', 'rb'):
        return f'def {name}('
    if ext == 'js':
        return f'function {camel(name)}('
    return dart[:dart.index('(') + 1]


if __name__ == '__main__':
    for ext in ('py', 'rb', 'js', 'dart'):
        full = open(os.path.join(STUFEN, f'poisson.{ext}')).read()
        mark = full.index(MARK)
        head = full[:mark].rstrip(' #/').rstrip()
        # students find a good omega themselves: the files start with 1
        for old, new in (('OMEGA = 1.9 ', 'OMEGA = 1.0 '), ('OMEGA = 1.9;', 'OMEGA = 1.0;'), ('sorOmega = 1.9;', 'sorOmega = 1.0;')):
            head = head.replace(old, new)
        assert '1.9' not in head, ext
        head += '\n\n\n' if ext == 'py' else '\n\n'
        comment = '#' if ext in ('py', 'rb') else '//'
        starts = [full.index(definition(ext, n, d), mark) for n, _, d in STUBS]
        bodies = {n: full[a:b].rstrip() + '\n' for (n, _, _), a, b in zip(STUBS, starts, starts[1:] + [len(full)])}
        gap = '\n\n' if ext == 'py' else '\n'
        for stage, (done, plain) in STAGES.items():
            if ext == 'dart' and len(done) < len(STUBS):
                intro = f'{MARK} Jede Funktion wirft noch einen Fehler; ersetze\n// die Zeile durch deinen Code.\n\n'
            else:
                intro = f'{MARK}\n\n' + ('\n' if ext == 'py' else '')
            parts = []
            for name, params, dart in STUBS:
                if name in done:
                    body = bodies[name]
                    if plain:
                        for old, new in PLAIN[ext]:
                            body = body.replace(old, new)
                    parts.append(body)
                else:
                    parts.append(stub(ext, name, params, dart))
            text = head + comment + ' ' + intro + gap.join(parts)
            if plain:
                for old, _ in PLAIN[ext]:
                    assert old not in text, (ext, stage, old)
            path = os.path.join(OUT, f'poisson.{ext}') if stage is None else os.path.join(STUFEN, f'{stage}.{ext}')
            open(path, 'w').write(text)
            print(os.path.relpath(path, os.path.join(HERE, '..', '..', '..', '..')))
