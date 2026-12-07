#!/usr/bin/env python3
"""Writes the starter files of »Sphere Tracing« (src/static/sphere-tracing/
tracing.{py,rb,js,dart}) from the finished ones in stufen/: everything before
»Ab hier schreibst du« as it is (vectors, noise, box), then the given scene,
the constants and blended without its division (the task »teilen« adds
it), then the functions students write as empty stubs.

    src/content/sphere-tracing/bilder/starter.py
"""
import os

HERE = os.path.dirname(os.path.abspath(__file__))
STUFEN = os.path.join(os.path.dirname(HERE), 'stufen')
OUT = os.path.join(HERE, '..', '..', '..', 'static', 'sphere-tracing')
MARK = 'Ab hier schreibst du.'

# name, Python parameters, Dart signature
STUBS = [
    ('sphere', 'p, center, radius', 'double sphere(List<num> p, List<num> center, num radius)'),
    ('plane', 'p, height', 'double plane(List<num> p, num height)'),
    ('torus', 'p, center, big, small', 'double torus(List<num> p, List<num> center, num big, num small)'),
    ('union', 'a, b', 'double union(num a, num b)'),
    ('intersection', 'a, b', 'double intersection(num a, num b)'),
    ('difference', 'a, b', 'double difference(num a, num b)'),
    ('carved', 'p', 'double carved(List<num> p)'),
    ('trace', 'origin, direction, distance=scene', 'double? trace(List<num> origin, List<num> direction, [Distance distance = scene])'),
    ('steps', 'origin, direction, distance=scene', 'int steps(List<num> origin, List<num> direction, [Distance distance = scene])'),
    ('normal', 'p, distance=scene', 'List<double> normal(List<num> p, [Distance distance = scene])'),
    ('light', 'p, n, distance=scene', 'double light(List<num> p, List<num> n, [Distance distance = scene])'),
    ('blend', 'fa, fb, ra, rb, p', 'double blend(num fa, num fb, num ra, num rb, num p)'),
    ('lava', 'p', 'double lava(List<num> p)'),
    ('soft_shadow', 'p, k, distance=scene', 'double softShadow(List<num> p, num k, [Distance distance = scene])'),
]

GIVEN = {
    'py': '''# die Szene: ein Boden, eine Kugel und ein Torus
def scene(p):
    return union(plane(p, 0), union(sphere(p, [-1, 1, 1], 1), torus(p, [1.4, 0.3, 0.6], 0.8, 0.3)))


EPSILON = 0.001
FAR = 30
LIGHT = normalize([-0.6, 1, -0.5])


# die Kugel und der Torus, verschmolzen mit deinem blend
def blended(p):
    melted = blend(sphere(p, [-0.2, 1, 1], 1), torus(p, [1.1, 0.3, 0.6], 0.8, 0.3), 0.6, 0.6, 2)
    return union(plane(p, 0), melted)
''',
    'rb': '''# die Szene: ein Boden, eine Kugel und ein Torus
def scene(p)
    union(plane(p, 0), union(sphere(p, [-1, 1, 1], 1), torus(p, [1.4, 0.3, 0.6], 0.8, 0.3)))
end

EPSILON = 0.001
FAR = 30
LIGHT = normalize([-0.6, 1, -0.5])

# die Kugel und der Torus, verschmolzen mit deinem blend
def blended(p)
    melted = blend(sphere(p, [-0.2, 1, 1], 1), torus(p, [1.1, 0.3, 0.6], 0.8, 0.3), 0.6, 0.6, 2)
    union(plane(p, 0), melted)
end
''',
    'js': '''// die Szene: ein Boden, eine Kugel und ein Torus
function scene(p) {
    return union(plane(p, 0), union(sphere(p, [-1, 1, 1], 1), torus(p, [1.4, 0.3, 0.6], 0.8, 0.3)));
}

const EPSILON = 0.001;
const FAR = 30;
const LIGHT = normalize([-0.6, 1, -0.5]);

// die Kugel und der Torus, verschmolzen mit deinem blend
function blended(p) {
    const melted = blend(sphere(p, [-0.2, 1, 1], 1), torus(p, [1.1, 0.3, 0.6], 0.8, 0.3), 0.6, 0.6, 2);
    return union(plane(p, 0), melted);
}
''',
    'dart': '''// die Szene: ein Boden, eine Kugel und ein Torus
double scene(List<num> p) {
  return union(plane(p, 0), union(sphere(p, [-1, 1, 1], 1), torus(p, [1.4, 0.3, 0.6], 0.8, 0.3)));
}

const epsilon = 0.001;
const far = 30.0;
final lightDirection = normalize([-0.6, 1, -0.5]);

// die Kugel und der Torus, verschmolzen mit deinem blend
double blended(List<num> p) {
  final melted = blend(sphere(p, [-0.2, 1, 1], 1), torus(p, [1.1, 0.3, 0.6], 0.8, 0.3), 0.6, 0.6, 2);
  return union(plane(p, 0), melted);
}
''',
}


def camel(name):
    head, *rest = name.split('_')
    return head + ''.join(w.capitalize() for w in rest)


def ruby_params(params):
    return params.replace('distance=scene', 'distance = method(:scene)')


def js_params(params):
    return params.replace('distance=scene', 'distance = scene')


for ext in ('py', 'rb', 'js', 'dart'):
    full = open(os.path.join(STUFEN, f'tracing.{ext}')).read()
    # everything before the comment line with MARK, then blank lines
    head = full[:full.index(MARK)]
    head = head.rstrip(' #/').rstrip()
    head += '\n\n\n' if ext == 'py' else '\n\n'
    comment = '#' if ext in ('py', 'rb') else '//'
    stubs = []
    for name, params, dart in STUBS:
        if ext == 'py':
            stubs.append(f'def {name}({params}):\n    pass\n')
        elif ext == 'rb':
            stubs.append(f'def {name}({ruby_params(params)})\nend\n')
        elif ext == 'js':
            stubs.append(f'function {camel(name)}({js_params(params)}) {{\n}}\n')
        else:
            stubs.append(f'{dart} {{\n  throw UnimplementedError();\n}}\n')
    gap = '\n\n' if ext == 'py' else '\n'
    if ext == 'dart':
        intro = f'{MARK} Jede Funktion wirft noch einen Fehler; ersetze\n// die Zeile durch deinen Code.\n\n'
    else:
        intro = f'{MARK}\n\n' + ('\n' if ext == 'py' else '')

    text = head + GIVEN[ext] + gap + comment + ' ' + intro + gap.join(stubs)
    open(os.path.join(OUT, f'tracing.{ext}'), 'w').write(text)
    print(f'tracing.{ext}')
