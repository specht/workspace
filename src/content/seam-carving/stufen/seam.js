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
    while (mask.some((row) => row.some((v) => v))) {
        const e = energy(picture);
        for (let y = 0; y < e.length; y++) {
            for (let x = 0; x < e[0].length; x++) {
                if (mask[y][x]) e[y][x] = REMOVE;
            }
        }
        const path = seam(cumulative(e));
        picture = removeSeam(picture, path);
        mask = removeSeam(mask, path);
    }
    return picture;
}

function firstSeams(picture, k) {
    let places = picture.map((row) => row.map((_, x) => x));
    const seams = [];
    for (let i = 0; i < k; i++) {
        const path = seam(cumulative(energy(picture)));
        seams.push(path.map((x, y) => places[y][x]));
        picture = removeSeam(picture, path);
        places = removeSeam(places, path);
    }
    return seams;
}

function widen(picture, k) {
    const width = picture[0].length;
    const doubled = picture.map(() => new Set());
    for (const path of firstSeams(picture, k)) {
        path.forEach((x, y) => doubled[y].add(x));
    }
    return picture.map((row, y) => {
        const result = [];
        for (let x = 0; x < width; x++) {
            result.push(row[x]);
            if (doubled[y].has(x)) {
                const right = x + 1 < width ? row[x + 1] : row[x];
                result.push([0, 1, 2].map((c) => Math.floor((row[x][c] + right[c]) / 2)));
            }
        }
        return result;
    });
}

function indexMap(picture, k) {
    const V = picture.map((row) => row.map(() => k));
    firstSeams(picture, k).forEach((path, t) => {
        path.forEach((x, y) => { V[y][x] = t; });
    });
    return V;
}

function resize(picture, V, width) {
    const limit = picture[0].length - width;
    return picture.map((row, y) => row.filter((_, x) => V[y][x] >= limit));
}

function costs(picture, y, x) {
    const height = picture.length, width = picture[0].length;
    const at = (qy, qx) => (qy >= 0 && qy < height && qx >= 0 && qx < width ? picture[qy][qx] : picture[y][x]);
    const left = at(y, x - 1), right = at(y, x + 1), above = at(y - 1, x);
    const up = difference(right, left);
    return [up + difference(above, left), up, up + difference(above, right)];
}

function cumulativeForward(picture) {
    const height = picture.length, width = picture[0].length;
    const M = [picture[0].map((_, x) => costs(picture, 0, x)[1])];
    for (let y = 1; y < height; y++) {
        const row = [];
        for (let x = 0; x < width; x++) {
            const c = costs(picture, y, x);
            let best = M[y - 1][x] + c[1];
            if (x > 0) best = Math.min(best, M[y - 1][x - 1] + c[0]);
            if (x + 1 < width) best = Math.min(best, M[y - 1][x + 1] + c[2]);
            row.push(best);
        }
        M.push(row);
    }
    return M;
}

function seamForward(picture, M) {
    const width = M[0].length;
    const last = M[M.length - 1];
    let x = last.indexOf(Math.min(...last));
    const path = [x];
    for (let y = M.length - 1; y > 0; y--) {
        const c = costs(picture, y, x);
        let best = null, step = 0;
        for (const dx of [-1, 0, 1]) {
            if (x + dx < 0 || x + dx >= width) continue;
            const v = M[y - 1][x + dx] + c[dx + 1];
            if (best === null || v < best) {
                best = v;
                step = dx;
            }
        }
        x += step;
        path.push(x);
    }
    return path.reverse();
}

function carveForward(picture, k) {
    for (let i = 0; i < k; i++) picture = removeSeam(picture, seamForward(picture, cumulativeForward(picture)));
    return picture;
}
