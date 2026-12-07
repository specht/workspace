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
}

function difference(a, b) {
}

function overlapError(out, y, x, candidate, overlap) {
}

function choose(errors, tolerance) {
}

function cumulative(e) {
}

function cut(E) {
}

function pasteCut(out, y, x, candidate, overlap) {
}

function quilt(sample, size, overlap, columns, rows) {
}

function wrappedError(out, y, x, candidate, overlap) {
}

function pasteSeamless(out, y, x, candidate, overlap) {
}

function quiltSeamless(sample, size, overlap, columns, rows) {
}
