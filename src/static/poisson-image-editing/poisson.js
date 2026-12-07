// Poisson Image Editing: alle Funktionen fertig, nach Patrick Pérez, Michel
// Gangnet und Andrew Blake, »Poisson Image Editing« (SIGGRAPH 2003).
// Eine Farbe ist ein Array [r, g, b] mit Werten von 0 bis 255, ein Bild ein
// Array von Zeilen, jede Zeile ein Array von Farben: bild[y][x] ist das Pixel
// in Zeile y und Spalte x. Gerechnet wird mit einem Kanal nach dem anderen:
// ein Kanal ist ein Array von Zeilen mit Zahlen, eine Maske (Omega im Paper)
// ein Array von Zeilen mit true und false.

// Gegeben: ein Kanal aus einem Bild, drei Kanäle zurück zu einem Bild
// (gerundet, auf 0 bis 255 begrenzt), ein Kanal voller gleicher Zahlen.
function channel(picture, c) {
    return picture.map((row) => row.map((color) => color[c]));
}

function combine(red, green, blue) {
    const byte = (v) => Math.max(0, Math.min(255, Math.floor(v + 0.5)));
    return red.map((row, y) => row.map((_, x) => [byte(red[y][x]), byte(green[y][x]), byte(blue[y][x])]));
}

function grid(width, height, value) {
    return Array.from({ length: height }, () => Array.from({ length: width }, () => value));
}

// Gegeben: Masken, ein Rechteck von left bis right und von top bis bottom
// (jeweils mit dem Rand) und eine Ellipse um (cx, cy) mit den Radien rx und ry.
function box(width, height, left, top, right, bottom) {
    return Array.from({ length: height }, (_, y) =>
        Array.from({ length: width }, (_, x) => left <= x && x <= right && top <= y && y <= bottom));
}

function ellipse(width, height, cx, cy, rx, ry) {
    return Array.from({ length: height }, (_, y) =>
        Array.from({ length: width }, (_, x) => ((x - cx) / rx) ** 2 + ((y - cy) / ry) ** 2 <= 1));
}

// Gegeben: ein Bild in Graustufen, mit der Helligkeit jeder Farbe.
function grey(picture) {
    return picture.map((row) => row.map((c) => {
        const v = Math.floor(0.299 * c[0] + 0.587 * c[1] + 0.114 * c[2] + 0.5);
        return [v, v, v];
    }));
}

const LIMIT = 0.01;        // aufhören, wenn sich kein Pixel mehr um so viel ändert
const MAX_SWEEPS = 5000;   // aber spätestens nach so vielen Durchgängen
const OMEGA = 1.0;         // für die Überrelaxation

// Ab hier schreibst du.

function neighbors(x, y, width, height) {
}

function sweep(f, mask, b) {
}

function solve(f, mask, b) {
}

function fill(picture, mask) {
}

function laplacian(g, x, y) {
}

function clone(dest, src, mask) {
}

function mixedGuidance(fs, g, x, y) {
}

function cloneMixed(dest, src, mask) {
}

function decolor(picture, mask) {
}

function tileable(picture) {
}
