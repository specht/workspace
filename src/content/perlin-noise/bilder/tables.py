#!/usr/bin/env python3
"""The lattice of »Marmor, Wolken und Feuer«: a permutation of 0 to 255 and
256 triples of whole numbers from -128 to 127, from random.Random(1985),
printed as the given part of the starter in each language, so that every
language gets the same numbers and the checks the same results.

    src/content/perlin-noise/bilder/tables.py LANGUAGE

prints the block for ruby, python, dart or javascript; the starters and the
finished files in stufen/ begin with it.
"""
import random
import sys

rng = random.Random(1985)
PERM = list(range(256))
rng.shuffle(PERM)
TABLE = [[rng.randint(-128, 127) for _ in range(3)] for _ in range(256)]


def rows(items, per, fmt):
    out = []
    for i in range(0, len(items), per):
        out.append(', '.join(fmt(x) for x in items[i:i + per]))
    return out


def block(lang):
    perm = rows(PERM, 16, str)
    table = rows(TABLE, 8, lambda t: f'[{t[0]}, {t[1]}, {t[2]}]')
    if lang == 'ruby':
        return ('# Gegeben, nicht ändern: die Zufallszahlen des Gitters (Perlins H).\n'
                'PERM = [\n' + ',\n'.join('    ' + r for r in perm) + '\n].freeze\n\n'
                'TABLE = [\n' + ',\n'.join('    ' + r for r in table) + '\n].freeze\n\n'
                '# Die lineare Gleichung des Gitterpunkts (ix, iy): Gradient [a, b] und Wert d\n'
                'def lattice(ix, iy)\n'
                '    a, b, d = TABLE[PERM[(PERM[ix & 255] + iy) & 255]]\n'
                '    [a / 128.0, b / 128.0, d / 256.0]\n'
                'end\n')
    if lang == 'python':
        return ('# Gegeben, nicht ändern: die Zufallszahlen des Gitters (Perlins H).\n'
                'PERM = [\n' + ',\n'.join('    ' + r for r in perm) + ',\n]\n\n'
                'TABLE = [\n' + ',\n'.join('    ' + r for r in table) + ',\n]\n\n\n'
                '# Die lineare Gleichung des Gitterpunkts (ix, iy): Gradient [a, b] und Wert d\n'
                'def lattice(ix, iy):\n'
                '    a, b, d = TABLE[PERM[(PERM[ix & 255] + iy) & 255]]\n'
                '    return [a / 128, b / 128, d / 256]\n')
    if lang == 'dart':
        return ('// Gegeben, nicht ändern: die Zufallszahlen des Gitters (Perlins H).\n'
                'const perm = [\n' + ',\n'.join('  ' + r for r in perm) + ',\n];\n\n'
                'const table = [\n' + ',\n'.join('  ' + r for r in table) + ',\n];\n\n'
                '// Die lineare Gleichung des Gitterpunkts (ix, iy): Gradient [a, b] und Wert d\n'
                'List<double> lattice(int ix, int iy) {\n'
                '  final t = table[perm[(perm[ix & 255] + iy) & 255]];\n'
                '  return [t[0] / 128, t[1] / 128, t[2] / 256];\n'
                '}\n')
    if lang == 'javascript':
        return ('// Gegeben, nicht ändern: die Zufallszahlen des Gitters (Perlins H).\n'
                'const PERM = [\n' + ',\n'.join('    ' + r for r in perm) + ',\n];\n\n'
                'const TABLE = [\n' + ',\n'.join('    ' + r for r in table) + ',\n];\n\n'
                '// Die lineare Gleichung des Gitterpunkts (ix, iy): Gradient [a, b] und Wert d\n'
                'function lattice(ix, iy) {\n'
                '    const [a, b, d] = TABLE[PERM[(PERM[ix & 255] + iy) & 255]];\n'
                '    return [a / 128, b / 128, d / 256];\n'
                '}\n')
    raise SystemExit(f'unknown language {lang}')


if __name__ == '__main__':
    sys.stdout.write(block(sys.argv[1]))
