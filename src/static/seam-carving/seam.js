// Seam Carving: alle Funktionen fertig, nach Shai Avidan und Ariel Shamir,
// »Seam Carving for Content-Aware Image Resizing« (SIGGRAPH 2007).
// Eine Farbe ist ein Array [r, g, b] mit Werten von 0 bis 255, ein Bild ein
// Array von Zeilen, jede Zeile ein Array von Farben: bild[y][x] ist das Pixel
// in Zeile y und Spalte x. Eine Naht ist ein Array mit einer Spalte für jede
// Zeile, von oben nach unten.

// Gegeben: wie verschieden zwei Farben sind, die Unterschiede der drei Kanäle
// als Beträge zusammengezählt.
function difference(a, b) {
    return Math.abs(a[0] - b[0]) + Math.abs(a[1] - b[1]) + Math.abs(a[2] - b[2]);
}

// Gegeben: eine Maske, true in einem Rechteck von left bis right und von top bis
// bottom (jeweils mit dem Rand), sonst false.
function box(width, height, left, top, right, bottom) {
    return Array.from({ length: height }, (_, y) =>
        Array.from({ length: width }, (_, x) => left <= x && x <= right && top <= y && y <= bottom));
}

const REMOVE = -1000000;    // die Energie der Pixel, die verschwinden sollen

// Ab hier schreibst du.

function energy(picture) {
}

function removeColumns(picture, k) {
}

function removePixels(picture, k) {
}

function cumulative(e) {
}

function seam(M) {
}

function removeSeam(grid, path) {
}

function carve(picture, k) {
}

function transpose(grid) {
}

function carveHeight(picture, k) {
}

function removeObject(picture, mask) {
}

function firstSeams(picture, k) {
}

function widen(picture, k) {
}

function indexMap(picture, k) {
}

function resize(picture, V, width) {
}

function costs(picture, y, x) {
}

function cumulativeForward(picture) {
}

function seamForward(picture, M) {
}

function carveForward(picture, k) {
}
