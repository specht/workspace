// Median Cut und Dithering: dither genau wie im Paper, ohne Grenze für die Werte (der Stand vor »Die Schlieren«), nach Heckbert,
// »Color Image Quantization for Frame Buffer Display« (SIGGRAPH 1982).
// Eine Farbe ist ein Array [r, g, b] mit Werten von 0 bis 255, ein Bild
// eine Liste von Farben, Zeile für Zeile.

// Measuring Quantization Error: der Abstand zweier Farben, im Quadrat
function distance(a, b) {
    return (a[0] - b[0]) ** 2 + (a[1] - b[1]) ** 2 + (a[2] - b[2]) ** 2;
}

// Phase 3: die Farbe der Palette, die einer Farbe am nächsten liegt
function nearest(color, palette) {
    let best = palette[0];
    for (const p of palette) {
        if (distance(color, p) < distance(color, best)) best = p;
    }
    return best;
}

// Phase 4: das Bild neu zeichnen, jedes Pixel in der nächsten Farbe
function redraw(pixels, palette) {
    return pixels.map((color) => nearest(color, palette));
}

// Phase 1: 5 statt 8 Bit je Farbe, auf ein Vielfaches von 8 abgerundet
function coarse(color) {
    return color.map((v) => v - (v % 8));
}

// Phase 2, der Popularity Algorithm: die k häufigsten groben Farben
function popularity(pixels, k) {
    const counts = new Map();
    for (const color of pixels) {
        const key = coarse(color).join(',');
        counts.set(key, (counts.get(key) || 0) + 1);
    }
    return [...counts.entries()]
        .sort((a, b) => b[1] - a[1])
        .slice(0, k)
        .map(([key]) => key.split(',').map(Number));
}

// Median Cut: die Richtung, in der die Farben am weitesten auseinanderliegen
function longestSide(colors) {
    let best = 0, bestRange = -1;
    for (let c = 0; c < 3; c++) {
        // eine Schleife statt Math.max(...): die Liste hat bis zu 666 000 Farben
        let min = 255, max = 0;
        for (const color of colors) {
            min = Math.min(min, color[c]);
            max = Math.max(max, color[c]);
        }
        const range = max - min;
        if (range > bestRange) {
            best = c;
            bestRange = range;
        }
    }
    return best;
}

// eine Box am Median teilen: nach der längsten Seite sortieren, halbieren
function split(colors) {
    const c = longestSide(colors);
    const sorted = [...colors].sort((a, b) => a[c] - b[c]);
    const half = Math.floor(sorted.length / 2);
    return [sorted.slice(0, half), sorted.slice(half)];
}

// die Farbe, die eine Box vertritt: der Mittelwert, gerundet
function average(colors) {
    const sum = [0, 0, 0];
    for (const color of colors) {
        for (let c = 0; c < 3; c++) sum[c] += color[c];
    }
    return sum.map((s) => Math.round(s / colors.length));
}

// Phase 2, Median Cut: so lange die Box mit den meisten Farben teilen,
// bis es k Boxen sind; jede gibt ihren Mittelwert
function medianCut(pixels, k) {
    let boxes = [pixels];
    while (boxes.length < k) {
        let i = 0;
        for (let j = 1; j < boxes.length; j++) {
            if (boxes[j].length > boxes[i].length) i = j;
        }
        if (boxes[i].length < 2) break;
        const [a, b] = split(boxes[i]);
        boxes.splice(i, 1, a, b);
    }
    return boxes.map(average);
}

// Phase 4 mit Dithering: der Fehler jedes Pixels geht zu 3/8 nach rechts,
// zu 3/8 nach unten und zu 1/4 schräg nach rechts unten; was über den Rand
// fällt, verfällt. Dazu, was das Paper nicht sagt: jeder Wert bleibt
// zwischen 0 und 255, sonst wächst der Fehler, wo die Palette eine Farbe
// nicht mischen kann, und läuft als Schliere durchs Bild.
function dither(pixels, width, palette) {
    const work = pixels.map((color) => [...color]);
    const out = [];
    const height = pixels.length / width;
    for (let y = 0; y < height; y++) {
        for (let x = 0; x < width; x++) {
            const i = y * width + x;
            const chosen = nearest(work[i], palette);
            out[i] = chosen;
            const error = work[i].map((v, c) => v - chosen[c]);
            const spread = [[1, 0, 3 / 8], [0, 1, 3 / 8], [1, 1, 1 / 4]];
            for (const [dx, dy, share] of spread) {
                if (x + dx < width && y + dy < height) {
                    const n = work[(y + dy) * width + x + dx];
                    for (let c = 0; c < 3; c++) n[c] += error[c] * share;
                }
            }
        }
    }
    return out;
}

// Üben und knobeln: die vier Gewichte, wie Floyd und Steinberg sie 1975
// angaben und wie sie heute in den Lehrbüchern stehen
function ditherClassic(pixels, width, palette) {
    const work = pixels.map((color) => [...color]);
    const out = [];
    const height = pixels.length / width;
    for (let y = 0; y < height; y++) {
        for (let x = 0; x < width; x++) {
            const i = y * width + x;
            const chosen = nearest(work[i], palette);
            out[i] = chosen;
            const error = work[i].map((v, c) => v - chosen[c]);
            const spread = [[1, 0, 7 / 16], [-1, 1, 3 / 16], [0, 1, 5 / 16], [1, 1, 1 / 16]];
            for (const [dx, dy, share] of spread) {
                if (x + dx >= 0 && x + dx < width && y + dy < height) {
                    const n = work[(y + dy) * width + x + dx];
                    for (let c = 0; c < 3; c++) n[c] = Math.min(255, Math.max(0, n[c] + error[c] * share));
                }
            }
        }
    }
    return out;
}

// Üben und knobeln: ein Schritt von Lloyds Verfahren (»A Fixed Point
// Algorithm for Improving a Quantizer«): jede Farbe der Palette wird der
// Mittelwert der Pixel, die ihr am nächsten liegen; eine Farbe, der kein
// Pixel am nächsten liegt, bleibt
function improve(pixels, palette) {
    const groups = palette.map(() => []);
    for (const color of pixels) {
        let best = 0;
        for (let j = 1; j < palette.length; j++) {
            if (distance(color, palette[j]) < distance(color, palette[best])) best = j;
        }
        groups[best].push(color);
    }
    return palette.map((p, j) => (groups[j].length > 0 ? average(groups[j]) : p));
}
