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
    const height = picture.length, width = picture[0].length;
    const e = [];
    for (let y = 0; y < height; y++) {
        const row = [];
        for (let x = 0; x < width; x++) {
            const p = picture[y][x];
            let total = 0;
            if (width > 1) total += difference(p, x + 1 < width ? picture[y][x + 1] : picture[y][x - 1]);
            if (height > 1) total += difference(p, y + 1 < height ? picture[y + 1][x] : picture[y - 1][x]);
            row.push(total);
        }
        e.push(row);
    }
    return e;
}

function removeColumns(picture, k) {
    const e = energy(picture);
    const width = e[0].length;
    const sums = [];
    for (let x = 0; x < width; x++) sums.push(e.reduce((s, row) => s + row[x], 0));
    const order = [...Array(width).keys()].sort((a, b) => sums[a] - sums[b] || a - b);
    const gone = new Set(order.slice(0, k));
    return picture.map((row) => row.filter((_, x) => !gone.has(x)));
}

function removePixels(picture, k) {
    const e = energy(picture);
    return picture.map((row, y) => {
        const order = [...Array(row.length).keys()].sort((a, b) => e[y][a] - e[y][b] || a - b);
        const gone = new Set(order.slice(0, k));
        return row.filter((_, x) => !gone.has(x));
    });
}

function cumulative(e) {
    const M = [e[0].slice()];
    for (let y = 1; y < e.length; y++) {
        const above = M[y - 1];
        M.push(e[y].map((v, x) => v + Math.min(...above.slice(Math.max(0, x - 1), x + 2))));
    }
    return M;
}

function seam(M) {
    const last = M[M.length - 1];
    let x = last.indexOf(Math.min(...last));
    const path = [x];
    for (let y = M.length - 2; y >= 0; y--) {
        const lo = Math.max(0, x - 1);
        const row = M[y].slice(lo, x + 2);
        x = lo + row.indexOf(Math.min(...row));
        path.push(x);
    }
    return path.reverse();
}

function removeSeam(grid, path) {
    return grid.map((row, y) => [...row.slice(0, path[y]), ...row.slice(path[y] + 1)]);
}

function carve(picture, k) {
    for (let i = 0; i < k; i++) picture = removeSeam(picture, seam(cumulative(energy(picture))));
    return picture;
}

function transpose(grid) {
    return grid[0].map((_, x) => grid.map((row) => row[x]));
}

function carveHeight(picture, k) {
    return transpose(carve(transpose(picture), k));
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
