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
const OMEGA = 1.9;         // für die Überrelaxation

// Ab hier schreibst du.

function neighbors(x, y, width, height) {
    return [[x - 1, y], [x + 1, y], [x, y - 1], [x, y + 1]]
        .filter(([qx, qy]) => qx >= 0 && qx < width && qy >= 0 && qy < height);
}

function sweep(f, mask, b, omega = 1) {
    const height = f.length, width = f[0].length;
    let largest = 0;
    for (let y = 0; y < height; y++) {
        for (let x = 0; x < width; x++) {
            if (!mask[y][x]) continue;
            const n = neighbors(x, y, width, height);
            let total = b[y][x];
            for (const [qx, qy] of n) total += f[qy][qx];
            const value = f[y][x] + omega * (total / n.length - f[y][x]);
            largest = Math.max(largest, Math.abs(value - f[y][x]));
            f[y][x] = value;
        }
    }
    return largest;
}

function solve(f, mask, b, omega = 1) {
    let count = 0;
    while (count < MAX_SWEEPS) {
        count++;
        if (sweep(f, mask, b, omega) < LIMIT) break;
    }
    return count;
}

function fill(picture, mask) {
    const zero = grid(picture[0].length, picture.length, 0);
    const channels = [0, 1, 2].map((c) => {
        const f = channel(picture, c);
        solve(f, mask, zero, OMEGA);
        return f;
    });
    return combine(...channels);
}

function laplacian(g, x, y) {
    const n = neighbors(x, y, g[0].length, g.length);
    let total = n.length * g[y][x];
    for (const [qx, qy] of n) total -= g[qy][qx];
    return total;
}

function clone(dest, src, mask) {
    const channels = [0, 1, 2].map((c) => {
        const f = channel(dest, c), g = channel(src, c);
        const b = g.map((row, y) => row.map((_, x) => (mask[y][x] ? laplacian(g, x, y) : 0)));
        solve(f, mask, b, OMEGA);
        return f;
    });
    return combine(...channels);
}

function mixedGuidance(fs, g, x, y) {
    let total = 0;
    for (const [qx, qy] of neighbors(x, y, g[0].length, g.length)) {
        const d = fs[y][x] - fs[qy][qx];
        const s = g[y][x] - g[qy][qx];
        total += Math.abs(d) > Math.abs(s) ? d : s;
    }
    return total;
}

function cloneMixed(dest, src, mask) {
    const channels = [0, 1, 2].map((c) => {
        const f = channel(dest, c), g = channel(src, c);
        const b = g.map((row, y) => row.map((_, x) => (mask[y][x] ? mixedGuidance(f, g, x, y) : 0)));
        solve(f, mask, b, OMEGA);
        return f;
    });
    return combine(...channels);
}

function decolor(picture, mask) {
    return clone(grey(picture), picture, mask);
}

function tileable(picture) {
    const height = picture.length, width = picture[0].length;
    const mask = box(width, height, 1, 1, width - 2, height - 2);
    const channels = [0, 1, 2].map((c) => {
        const g = channel(picture, c), f = channel(picture, c);
        for (let x = 0; x < width; x++) f[0][x] = f[height - 1][x] = (g[0][x] + g[height - 1][x]) / 2;
        for (let y = 0; y < height; y++) f[y][0] = f[y][width - 1] = (g[y][0] + g[y][width - 1]) / 2;
        const corner = (g[0][0] + g[0][width - 1] + g[height - 1][0] + g[height - 1][width - 1]) / 4;
        f[0][0] = f[0][width - 1] = f[height - 1][0] = f[height - 1][width - 1] = corner;
        const b = g.map((row, y) => row.map((_, x) => (mask[y][x] ? laplacian(g, x, y) : 0)));
        solve(f, mask, b, OMEGA);
        return f.slice(0, height - 1).map((row) => row.slice(0, width - 1));
    });
    return combine(...channels);
}
