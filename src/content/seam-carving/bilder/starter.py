#!/usr/bin/env python3
"""Writes the starter files of »Seam Carving« (src/static/seam-carving/
seam.{py,rb,js,dart}) from the finished ones in stufen/: everything before
»Ab hier schreibst du« as it is (difference, box, REMOVE), then the functions
students write as empty stubs. Also the stages for teachers in stufen/:
seam-narrow (up to carve_height) and seam-insert (up to resize), the rest as
stubs.

    python3 src/content/seam-carving/bilder/starter.py
"""
import os

HERE = os.path.dirname(os.path.abspath(__file__))
STUFEN = os.path.join(os.path.dirname(HERE), 'stufen')
OUT = os.path.join(HERE, '..', '..', '..', 'static', 'seam-carving')
MARK = 'Ab hier schreibst du.'

# name, parameters, Dart signature
STUBS = [
    ('energy', 'picture', 'Grid energy(Picture picture)'),
    ('remove_columns', 'picture, k', 'Picture removeColumns(Picture picture, int k)'),
    ('remove_pixels', 'picture, k', 'Picture removePixels(Picture picture, int k)'),
    ('cumulative', 'e', 'Grid cumulative(Grid e)'),
    ('seam', 'M', 'List<int> seam(Grid m)'),
    ('remove_seam', 'grid, path', 'List<List<T>> removeSeam<T>(List<List<T>> grid, List<int> path)'),
    ('carve', 'picture, k', 'Picture carve(Picture picture, int k)'),
    ('transpose', 'grid', 'List<List<T>> transpose<T>(List<List<T>> grid)'),
    ('carve_height', 'picture, k', 'Picture carveHeight(Picture picture, int k)'),
    ('remove_object', 'picture, mask', 'Picture removeObject(Picture picture, Mask mask)'),
    ('first_seams', 'picture, k', 'List<List<int>> firstSeams(Picture picture, int k)'),
    ('widen', 'picture, k', 'Picture widen(Picture picture, int k)'),
    ('index_map', 'picture, k', 'Grid indexMap(Picture picture, int k)'),
    ('resize', 'picture, V, width', 'Picture resize(Picture picture, Grid v, int width)'),
    ('costs', 'picture, y, x', 'List<int> costs(Picture picture, int y, int x)'),
    ('cumulative_forward', 'picture', 'Grid cumulativeForward(Picture picture)'),
    ('seam_forward', 'picture, M', 'List<int> seamForward(Picture picture, Grid m)'),
    ('carve_forward', 'picture, k', 'Picture carveForward(Picture picture, int k)'),
]
NAMES = [s[0] for s in STUBS]
STAGES = {  # file: the functions already written
    None: [],
    'seam-narrow': NAMES[:NAMES.index('carve_height') + 1],
    'seam-insert': NAMES[:NAMES.index('resize') + 1],
}
# Ruby and JS use other names for two parameters
PARAMS = {'rb': {'M': 'm', 'V': 'v'}, 'js': {}}


def camel(name):
    head, *rest = name.split('_')
    return head + ''.join(w.capitalize() for w in rest)


def stub(ext, name, params, dart):
    if ext == 'py':
        return f'def {name}({params}):\n    pass\n'
    if ext == 'rb':
        for a, b in PARAMS['rb'].items():
            params = params.replace(a, b)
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
    root = os.path.join(HERE, '..', '..', '..', '..')
    for ext in ('py', 'rb', 'js', 'dart'):
        full = open(os.path.join(STUFEN, f'seam.{ext}')).read()
        mark = full.index(MARK)
        head = full[:mark].rstrip(' #/').rstrip()
        head += '\n\n\n' if ext == 'py' else '\n\n'
        comment = '#' if ext in ('py', 'rb') else '//'
        starts = [full.index(definition(ext, n, d), mark) for n, _, d in STUBS]
        assert starts == sorted(starts), ext
        bodies = {n: full[a:b].rstrip() + '\n' for (n, _, _), a, b in zip(STUBS, starts, starts[1:] + [len(full)])}
        gap = '\n\n' if ext == 'py' else '\n'
        for stage, done in STAGES.items():
            if ext == 'dart' and len(done) < len(STUBS):
                intro = f'{MARK} Jede Funktion wirft noch einen Fehler; ersetze\n// die Zeile durch deinen Code.\n\n'
            else:
                intro = f'{MARK}\n\n' + ('\n' if ext == 'py' else '')
            parts = [bodies[n] if n in done else stub(ext, n, p, d) for n, p, d in STUBS]
            text = head + comment + ' ' + intro + gap.join(parts)
            path = os.path.join(OUT, f'seam.{ext}') if stage is None else os.path.join(STUFEN, f'{stage}.{ext}')
            open(path, 'w').write(text)
            print(os.path.relpath(path, root))
