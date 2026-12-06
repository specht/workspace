#!/usr/bin/env python3
"""The three passes through a paper (S. Keshav, »How to Read a Paper«), as
three small sheets: what each pass reads is marked in pale amber.

    src/content/reference/papers/bilder/durchgaenge.py

writes durchgang-1.svg to durchgang-3.svg into the page's folder; then
src/scripts/render-svg.rb embeds the fonts and writes the dark versions.
The sheet uses the colours of paper (white, ink, grey bars for lines of
text) that stay the same in both modes; the labels below it use the page's.
"""

import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', '..', '..', '..', 'scripts'))
import drawings_container  # noqa: E402
drawings_container.ensure()

OUT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SHEET, EDGE, INK, LINE, HEAD = '#fdfdfd', '#c9ced6', '#1b1f24', '#9aa3ae', '#2457a6'
MARK, MARK_EDGE = '#fdecc8', '#b45309'
TEXT, NOTE = '#1f2937', '#6b7280'

W, H = 300, 410
X0, Y0, SW, SH = 30, 8, 240, 342     # the sheet
LX, RX, CW = 42, 154, 104            # left column, right column, column width


def bars(x, y, n, width, gap=7, last=0.6, colour=LINE, h=3):
    out = []
    for k in range(n):
        w = width * (last if k == n - 1 else 1)
        out.append(f'<rect x="{x}" y="{y + k * gap}" width="{w:.0f}" height="{h}" rx="1.5" fill="{colour}"/>')
    return out, y + n * gap


def sheet(pass_no):
    parts = {}   # name -> (list of svg elements, box for the mark)
    p = []
    # title, authors, abstract
    t, _ = bars(70, 22, 2, 160, gap=10, last=0.7, colour=INK, h=6)
    a, _ = bars(105, 48, 1, 90, colour=LINE)
    parts['title'] = (t + a, (60, 16, 180, 40))
    ab, _ = bars(62, 64, 4, 176, last=0.5)
    parts['abstract'] = (ab, (56, 58, 188, 32))
    # left column: introduction, related work, method with a formula
    y = 104
    for name, n in [('intro', 6), ('related', 4), ('method', 5)]:
        head = [f'<rect x="{LX}" y="{y}" width="{CW * 0.55:.0f}" height="4" rx="2" fill="{HEAD}"/>']
        parts[name + '-head'] = (head, (LX - 4, y - 4, CW * 0.55 + 8, 12))
        body, y2 = bars(LX, y + 10, n, CW)
        parts[name] = (body, (LX - 4, y + 6, CW + 8, n * 7 + 4))
        y = y2 + 8
    # the formula: a centred line of symbols, then more text of the method
    fy = y - 2
    formula = [f'<text x="{LX + CW / 2}" y="{fy + 11}" text-anchor="middle" font-size="11" font-style="italic" fill="{INK}">w = (ℓᵖ / (a + d))ᵇ</text>']
    parts['formula'] = (formula, (LX - 4, fy - 2, CW + 8, 18))
    body, _ = bars(LX, fy + 22, 5, CW)
    parts['method-2'] = (body, (LX - 4, fy + 18, CW + 8, 5 * 7 + 4))
    # right column: a figure, text, results with a figure, conclusion, references
    def figure(y, h):
        el = [f'<rect x="{RX}" y="{y}" width="{CW}" height="{h}" fill="{SHEET}" stroke="{LINE}" stroke-width="1"/>',
              f'<polyline points="{RX + 8},{y + h - 8} {RX + 34},{y + h * 0.4} {RX + 52},{y + h * 0.65} {RX + 74},{y + h * 0.3} {RX + CW - 8},{y + h - 8}" fill="none" stroke="{HEAD}" stroke-width="1.6"/>',
              f'<circle cx="{RX + 16}" cy="{y + 10}" r="{4 if h < 40 else 5}" fill="none" stroke="{LINE}" stroke-width="1.4"/>']
        cap, _ = bars(RX + 6, y + h + 6, 1, CW - 12, colour=LINE)
        return el + cap, (RX - 4, y - 4, CW + 8, h + 16)
    parts['figure-1'] = figure(102, 52)
    body, y = bars(RX, 176, 5, CW)
    parts['discussion'] = (body, (RX - 4, 172, CW + 8, 5 * 7 + 4))
    head = [f'<rect x="{RX}" y="{y + 6}" width="{CW * 0.45:.0f}" height="4" rx="2" fill="{HEAD}"/>']
    parts['results-head'] = (head, (RX - 4, y + 2, CW * 0.45 + 8, 12))
    parts['figure-2'] = figure(y + 18, 34)
    y = y + 18 + 34 + 16
    head = [f'<rect x="{RX}" y="{y + 4}" width="{CW * 0.5:.0f}" height="4" rx="2" fill="{HEAD}"/>']
    parts['conclusion-head'] = (head, (RX - 4, y, CW * 0.5 + 8, 12))
    body, y = bars(RX, y + 14, 3, CW)
    parts['conclusion'] = (body, (RX - 4, y - 3 * 7 - 4, CW + 8, 3 * 7 + 4))
    refs, _ = bars(RX, y + 6, 4, CW, gap=5, last=0.8, h=2)
    parts['references'] = (refs, (RX - 4, y + 2, CW + 8, 4 * 5 + 4))

    marked = {
        1: ['title', 'abstract', 'intro-head', 'related-head', 'method-head', 'results-head', 'conclusion-head',
            'figure-1', 'figure-2', 'conclusion', 'references'],
        2: [k for k in parts if k != 'formula'],
        3: list(parts),
    }[pass_no]

    p.append(f'<rect x="{X0}" y="{Y0}" width="{SW}" height="{SH}" rx="4" fill="{SHEET}" stroke="{EDGE}" stroke-width="1.2"/>')
    for name in marked:
        x, y, w, h = parts[name][1]
        p.append(f'<rect x="{x:.0f}" y="{y:.0f}" width="{w:.0f}" height="{h:.0f}" rx="3" fill="{MARK}"/>')
    for name, (els, _) in parts.items():
        p.extend(els)
    if pass_no == 2:
        # the formula only looked at: dashed
        x, y, w, h = parts['formula'][1]
        p.append(f'<rect x="{x:.0f}" y="{y:.0f}" width="{w:.0f}" height="{h:.0f}" rx="3" fill="none" stroke="{LINE}" stroke-width="1" stroke-dasharray="3 3"/>')
    if pass_no == 3:
        x, y, w, h = parts['formula'][1]
        p.append(f'<rect x="{x:.0f}" y="{y:.0f}" width="{w:.0f}" height="{h:.0f}" rx="3" fill="none" stroke="{MARK_EDGE}" stroke-width="1.4"/>')
        # your own code beside the paper: a small editor over the corner of the sheet
        ex, ey, ew, eh = 176, 262, 112, 78
        p.append(f'<rect x="{ex}" y="{ey}" width="{ew}" height="{eh}" rx="5" fill="{INK}" stroke="{MARK_EDGE}" stroke-width="1.4"/>')
        for k, (indent, width, colour) in enumerate([(0, 60, '#f384af'), (10, 72, LINE), (10, 50, '#fdecc8'), (20, 62, LINE), (10, 40, '#f384af'), (0, 20, LINE)]):
            p.append(f'<rect x="{ex + 10 + indent}" y="{ey + 12 + k * 10}" width="{width}" height="3" rx="1.5" fill="{colour}"/>')

    label, time = {
        1: ('1. Durchgang: überfliegen', '5 bis 10 Minuten'),
        2: ('2. Durchgang: verstehen', 'bis zu einer Stunde'),
        3: ('3. Durchgang: nachbauen', 'einige Stunden'),
    }[pass_no]
    p.append(f'<text x="{W / 2}" y="{Y0 + SH + 26}" text-anchor="middle" font-size="15" font-weight="600" fill="{TEXT}">{label}</text>')
    p.append(f'<text x="{W / 2}" y="{Y0 + SH + 46}" text-anchor="middle" font-size="14" fill="{NOTE}">{time}</text>')
    return (f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" width="{W}" height="{H}" '
            f'font-family="IBM Plex Sans, DejaVu Sans, sans-serif">\n' + '\n'.join(p) + '\n</svg>\n')


for k in (1, 2, 3):
    with open(os.path.join(OUT, f'durchgang-{k}.svg'), 'w') as f:
        f.write(sheet(k))
