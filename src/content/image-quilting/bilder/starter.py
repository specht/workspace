#!/usr/bin/env python3
"""Writes the starter files of »Image Quilting« (src/static/image-quilting/
quilting.{py,rb,js,dart}) from the finished ones in stufen/: everything
before »Ab hier schreibst du« as it is (the random numbers, blank, paste,
positions, the constants), then the functions students write as empty stubs.
Also the stages for teachers in stufen/: quilting-whole (up to quilt with
whole blocks, Figure 2 b) and quilting-cut (up to quilt with the cut), each
the finished functions so far and the rest as stubs.

    src/content/image-quilting/bilder/starter.py
"""
import os

HERE = os.path.dirname(os.path.abspath(__file__))
STUFEN = os.path.join(os.path.dirname(HERE), 'stufen')
OUT = os.path.join(HERE, '..', '..', '..', 'static', 'image-quilting')
MARK = 'Ab hier schreibst du.'

# name, parameters, Dart signature
STUBS = [
    ('block', 'image, y, x, size', 'Picture block(Picture image, int y, int x, int size)'),
    ('difference', 'a, b', 'int difference(Color a, Color b)'),
    ('overlap_error', 'out, y, x, candidate, overlap', 'int overlapError(Picture out, int y, int x, Picture candidate, int overlap)'),
    ('choose', 'errors, tolerance', 'List<int> choose(List<int> errors, double tolerance)'),
    ('cumulative', 'e', 'List<List<int>> cumulative(List<List<int>> e)'),
    ('cut', 'E', 'List<int> cut(List<List<int>> big)'),
    ('paste_cut', 'out, y, x, candidate, overlap', 'void pasteCut(Picture out, int y, int x, Picture candidate, int overlap)'),
    ('quilt', 'sample, size, overlap, columns, rows', 'Picture quilt(Picture sample, int size, int overlap, int columns, int rows)'),
    ('wrapped_error', 'out, y, x, candidate, overlap', 'int wrappedError(Picture out, int y, int x, Picture candidate, int overlap)'),
    ('paste_seamless', 'out, y, x, candidate, overlap', 'void pasteSeamless(Picture out, int y, int x, Picture candidate, int overlap)'),
    ('quilt_seamless', 'sample, size, overlap, columns, rows', 'Picture quiltSeamless(Picture sample, int size, int overlap, int columns, int rows)'),
]


def camel(name):
    head, *rest = name.split('_')
    return head + ''.join(w.capitalize() for w in rest)


def stub(ext, name, params, dart):
    if ext == 'py':
        return f'def {name}({params}):\n    pass\n'
    if ext == 'rb':
        return f'def {name}({params.replace("E", "big_e")})\nend\n'
    if ext == 'js':
        return f'function {camel(name)}({params}) {{\n}}\n'
    return f'{dart} {{\n  throw UnimplementedError();\n}}\n'


def definition(ext, name, dart):
    if ext in ('py', 'rb'):
        return f'def {name}('
    if ext == 'js':
        return f'function {camel(name)}('
    return dart[:dart.index('(') + 1]


# what changes in quilt for the stage with whole blocks
WHOLE = {
    'py': ('paste_cut(out, y, x, blocks[pick(choose(errors, TOLERANCE))], overlap)', 'paste(out, y, x, blocks[pick(choose(errors, TOLERANCE))])'),
    'rb': ('paste_cut(out, y, x, blocks[pick(choose(errors, TOLERANCE))], overlap)', 'paste(out, y, x, blocks[pick(choose(errors, TOLERANCE))])'),
    'js': ('pasteCut(out, y, x, blocks[pick(choose(errors, TOLERANCE))], overlap)', 'paste(out, y, x, blocks[pick(choose(errors, TOLERANCE))])'),
    'dart': ('pasteCut(out, y, x, blocks[pick(choose(errors, tolerance))], overlap)', 'paste(out, y, x, blocks[pick(choose(errors, tolerance))])'),
}
STAGES = {  # file: the functions already written
    None: [],
    'quilting-whole': ['block', 'difference', 'overlap_error', 'choose', 'quilt'],
    'quilting-cut': ['block', 'difference', 'overlap_error', 'choose', 'cumulative', 'cut', 'paste_cut', 'quilt'],
}

for ext in ('py', 'rb', 'js', 'dart'):
    full = open(os.path.join(STUFEN, f'quilting.{ext}')).read()
    mark = full.index(MARK)
    head = full[:mark].rstrip(' #/').rstrip()
    head += '\n\n\n' if ext == 'py' else '\n\n'
    comment = '#' if ext in ('py', 'rb') else '//'
    starts = [full.index(definition(ext, n, d), mark) for n, _, d in STUBS]
    bodies = {n: full[a:b].rstrip() + '\n' for (n, _, _), a, b in zip(STUBS, starts, starts[1:] + [len(full)])}
    gap = '\n\n' if ext == 'py' else '\n'
    for stage, done in STAGES.items():
        if ext == 'dart' and len(done) < len(STUBS):
            intro = f'{MARK} Jede Funktion wirft noch einen Fehler; ersetze\n// die Zeile durch deinen Code.\n\n'
        else:
            intro = f'{MARK}\n\n' + ('\n' if ext == 'py' else '')
        parts = []
        for name, params, dart in STUBS:
            if name in done:
                body = bodies[name]
                if stage == 'quilting-whole' and name == 'quilt':
                    old, new = WHOLE[ext]
                    assert old in body, (ext, old)
                    body = body.replace(old, new)
                parts.append(body)
            else:
                parts.append(stub(ext, name, params, dart))
        text = head + comment + ' ' + intro + gap.join(parts)
        path = os.path.join(OUT, f'quilting.{ext}') if stage is None else os.path.join(STUFEN, f'{stage}.{ext}')
        open(path, 'w').write(text)
        print(os.path.relpath(path, os.path.join(HERE, '..', '..', '..', '..')))
