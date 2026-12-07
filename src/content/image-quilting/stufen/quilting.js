// Image Quilting: alle Funktionen fertig, nach Alexei A. Efros und William T.
// Freeman, »Image Quilting for Texture Synthesis and Transfer« (SIGGRAPH 2001).
// Eine Farbe ist ein Array [r, g, b] mit Werten von 0 bis 255, ein Bild ein
// Array von Zeilen, jede Zeile ein Array von Farben: bild[y][x] ist das Pixel
// in Zeile y und Spalte x.

// Gegeben: ein Zufall, der in jeder Sprache dieselben Zahlen liefert.
let state = 1;

function seed(n) {
    state = n % 2147483647 || 1;
}

function pick(items) {
    state = state * 48271 % 2147483647;
    return items[state % items.length];
}

// Gegeben: ein schwarzes Bild, ein Block ins Bild kopiert, die Ecken der
// Blöcke im Beispiel, die infrage kommen (alle STRIDE Pixel einer).
function blank(height, width) {
    return Array.from({ length: height }, () => Array.from({ length: width }, () => [0, 0, 0]));
}

function paste(out, y, x, candidate) {
    for (let i = 0; i < candidate.length; i++) {
        for (let j = 0; j < candidate.length; j++) out[y + i][x + j] = candidate[i][j];
    }
}

function positions(sample, size, stride) {
    const result = [];
    for (let y = 0; y + size <= sample.length; y += stride) {
        for (let x = 0; x + size <= sample[0].length; x += stride) result.push([y, x]);
    }
    return result;
}

const TOLERANCE = 0.1;
const STRIDE = 2;

// Ab hier schreibst du.

function block(image, y, x, size) {
    return image.slice(y, y + size).map((row) => row.slice(x, x + size));
}

function difference(a, b) {
    return (a[0] - b[0]) ** 2 + (a[1] - b[1]) ** 2 + (a[2] - b[2]) ** 2;
}

function overlapError(out, y, x, candidate, overlap) {
    let total = 0;
    const size = candidate.length;
    for (let i = 0; i < size; i++) {
        for (let j = 0; j < size; j++) {
            if ((x > 0 && j < overlap) || (y > 0 && i < overlap)) {
                total += difference(candidate[i][j], out[y + i][x + j]);
            }
        }
    }
    return total;
}

function choose(errors, tolerance) {
    let best = errors[0];
    for (const e of errors) if (e < best) best = e;
    const result = [];
    for (let i = 0; i < errors.length; i++) if (errors[i] <= best * (1 + tolerance)) result.push(i);
    return result;
}

function cumulative(e) {
    const E = [e[0].slice()];
    for (let i = 1; i < e.length; i++) {
        const above = E[i - 1];
        const row = [];
        for (let j = 0; j < e[i].length; j++) {
            let m = above[j];
            if (j > 0 && above[j - 1] < m) m = above[j - 1];
            if (j + 1 < above.length && above[j + 1] < m) m = above[j + 1];
            row.push(e[i][j] + m);
        }
        E.push(row);
    }
    return E;
}

function cut(E) {
    const last = E[E.length - 1];
    let j = 0;
    for (let k = 1; k < last.length; k++) if (last[k] < last[j]) j = k;
    const path = [j];
    for (let i = E.length - 2; i >= 0; i--) {
        let best = Math.max(0, j - 1);
        for (let k = best + 1; k <= Math.min(E[i].length - 1, j + 1); k++) if (E[i][k] < E[i][best]) best = k;
        j = best;
        path.push(j);
    }
    return path.reverse();
}

function pasteCut(out, y, x, candidate, overlap) {
    const size = candidate.length;
    const keep = Array.from({ length: size }, () => Array(size).fill(true));
    if (x > 0) {
        const e = [];
        for (let i = 0; i < size; i++) {
            e.push([]);
            for (let j = 0; j < overlap; j++) e[i].push(difference(candidate[i][j], out[y + i][x + j]));
        }
        const path = cut(cumulative(e));
        for (let i = 0; i < size; i++) for (let j = 0; j < path[i]; j++) keep[i][j] = false;
    }
    if (y > 0) {
        const e = [];
        for (let j = 0; j < size; j++) {
            e.push([]);
            for (let i = 0; i < overlap; i++) e[j].push(difference(candidate[i][j], out[y + i][x + j]));
        }
        const path = cut(cumulative(e));
        for (let j = 0; j < size; j++) for (let i = 0; i < path[j]; i++) keep[i][j] = false;
    }
    for (let i = 0; i < size; i++) {
        for (let j = 0; j < size; j++) if (keep[i][j]) out[y + i][x + j] = candidate[i][j];
    }
}

function quilt(sample, size, overlap, columns, rows) {
    const step = size - overlap;
    const out = blank(rows * step + overlap, columns * step + overlap);
    const blocks = positions(sample, size, STRIDE).map((p) => block(sample, p[0], p[1], size));
    for (let r = 0; r < rows; r++) {
        for (let c = 0; c < columns; c++) {
            const y = r * step, x = c * step;
            const errors = blocks.map((b) => overlapError(out, y, x, b, overlap));
            pasteCut(out, y, x, blocks[pick(choose(errors, TOLERANCE))], overlap);
        }
    }
    return out;
}

function wrappedError(out, y, x, candidate, overlap) {
    const height = out.length, width = out[0].length;
    const size = candidate.length;
    const right = x + size > width, bottom = y + size > height;
    let total = 0;
    for (let i = 0; i < size; i++) {
        for (let j = 0; j < size; j++) {
            if ((x > 0 && j < overlap) || (y > 0 && i < overlap) ||
                (right && j >= size - overlap) || (bottom && i >= size - overlap)) {
                total += difference(candidate[i][j], out[(y + i) % height][(x + j) % width]);
            }
        }
    }
    return total;
}

function pasteSeamless(out, y, x, candidate, overlap) {
    const height = out.length, width = out[0].length;
    const size = candidate.length;
    const keep = Array.from({ length: size }, () => Array(size).fill(true));
    const old = (i, j) => out[(y + i) % height][(x + j) % width];
    const first = size - overlap;
    if (x > 0) {
        const e = [];
        for (let i = 0; i < size; i++) {
            e.push([]);
            for (let j = 0; j < overlap; j++) e[i].push(difference(candidate[i][j], old(i, j)));
        }
        const path = cut(cumulative(e));
        for (let i = 0; i < size; i++) for (let j = 0; j < path[i]; j++) keep[i][j] = false;
    }
    if (x + size > width) {
        const e = [];
        for (let i = 0; i < size; i++) {
            e.push([]);
            for (let j = first; j < size; j++) e[i].push(difference(candidate[i][j], old(i, j)));
        }
        const path = cut(cumulative(e));
        for (let i = 0; i < size; i++) for (let j = first + path[i] + 1; j < size; j++) keep[i][j] = false;
    }
    if (y > 0) {
        const e = [];
        for (let j = 0; j < size; j++) {
            e.push([]);
            for (let i = 0; i < overlap; i++) e[j].push(difference(candidate[i][j], old(i, j)));
        }
        const path = cut(cumulative(e));
        for (let j = 0; j < size; j++) for (let i = 0; i < path[j]; i++) keep[i][j] = false;
    }
    if (y + size > height) {
        const e = [];
        for (let j = 0; j < size; j++) {
            e.push([]);
            for (let i = first; i < size; i++) e[j].push(difference(candidate[i][j], old(i, j)));
        }
        const path = cut(cumulative(e));
        for (let j = 0; j < size; j++) for (let i = first + path[j] + 1; i < size; i++) keep[i][j] = false;
    }
    for (let i = 0; i < size; i++) {
        for (let j = 0; j < size; j++) if (keep[i][j]) out[(y + i) % height][(x + j) % width] = candidate[i][j];
    }
}

function quiltSeamless(sample, size, overlap, columns, rows) {
    const step = size - overlap;
    const out = blank(rows * step, columns * step);
    const blocks = positions(sample, size, STRIDE).map((p) => block(sample, p[0], p[1], size));
    for (let r = 0; r < rows; r++) {
        for (let c = 0; c < columns; c++) {
            const y = r * step, x = c * step;
            const errors = blocks.map((b) => wrappedError(out, y, x, b, overlap));
            pasteSeamless(out, y, x, blocks[pick(choose(errors, TOLERANCE))], overlap);
        }
    }
    return out;
}
