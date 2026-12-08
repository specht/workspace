// Zeigt, was die Funktionen in seam.js aus dem Leuchtturm machen. Hier musst
// du nichts ändern. Alles wird doppelt so groß gezeigt, damit man die Pixel
// sieht.

const CREDIT = ['Dietmar Rabich, »De Cocksdorp (NL), Leuchtturm -- 2026 -- 0325« (2026), CC BY-SA 4.0, zugeschnitten und verkleinert',
                'https://commons.wikimedia.org/wiki/File:De_Cocksdorp_(NL),_Leuchtturm_--_2026_--_0325.jpg'];
const NAMES = {
    energy: 'energy', columns: 'removeColumns', pixels: 'removePixels', seam: 'seam', narrow: 'carve',
    lower: 'carveHeight', mast: 'removeObject', back: 'widen', seams: 'firstSeams', widen: 'widen',
    index: 'resize', forward: 'carveForward',
};
const RED = [225, 30, 30];
const MAST = [11, 80, 18, 152];    // das Rechteck um den Mast: links, oben, rechts, unten
const SCALE = 2;
let lighthouse = null;
let multisize = null;    // die Index-Karte für den Schieberegler

function draw(canvas, rows) {
    const height = rows.length, width = rows[0].length;
    const small = document.createElement('canvas');
    small.width = width;
    small.height = height;
    const image = small.getContext('2d').createImageData(width, height);
    for (let y = 0; y < height; y++) {
        for (let x = 0; x < width; x++) {
            const c = rows[y][x];
            image.data.set([c[0], c[1], c[2], 255], (y * width + x) * 4);
        }
    }
    small.getContext('2d').putImageData(image, 0, 0);
    canvas.width = width * SCALE;
    canvas.height = height * SCALE;
    const g = canvas.getContext('2d');
    g.imageSmoothingEnabled = false;
    g.drawImage(small, 0, 0, canvas.width, canvas.height);
}

function load(file) {
    return new Promise((resolve, reject) => {
        const photo = new Image();
        photo.onload = () => {
            const c = document.createElement('canvas');
            c.width = photo.width;
            c.height = photo.height;
            const g = c.getContext('2d');
            g.drawImage(photo, 0, 0);
            const data = g.getImageData(0, 0, photo.width, photo.height).data;
            const rows = [];
            for (let y = 0; y < photo.height; y++) {
                const row = [];
                for (let x = 0; x < photo.width; x++) {
                    const i = (y * photo.width + x) * 4;
                    row.push([data[i], data[i + 1], data[i + 2]]);
                }
                rows.push(row);
            }
            resolve(rows);
        };
        photo.onerror = () => reject(new Error(`${file} lässt sich nicht laden`));
        photo.src = file;
    });
}

function say(text, problem) {
    const status = document.getElementById('status');
    status.textContent = text;
    status.className = problem ? 'problem' : '';
}

function isPicture(rows) {
    return Array.isArray(rows) && rows.length > 0 && Array.isArray(rows[0]) && rows[0].length > 0 &&
        rows.every((row) => Array.isArray(row) && row.every((c) => Array.isArray(c) && c.length === 3));
}

function copy(rows) {
    return rows.map((row) => row.map((c) => c.slice()));
}

function paint(picture, paths) {
    const result = copy(picture);
    for (const path of paths) path.forEach((x, y) => { result[y][x] = RED; });
    return result;
}

function run(scene, picture) {
    const width = picture[0].length, height = picture.length;
    switch (scene) {
        case 'energy': {
            const e = energy(picture);
            return e && e.map((row) => row.map((v) => { const g = Math.min(255, v); return [g, g, g]; }));
        }
        case 'columns': return removeColumns(picture, 112);
        case 'pixels': return removePixels(picture, 112);
        case 'seam': {
            const path = seam(cumulative(energy(picture)));
            return path && paint(picture, [path]);
        }
        case 'narrow': return carve(picture, 112);
        case 'lower': return carveHeight(picture, 50);
        case 'mast': return removeObject(picture, box(width, height, ...MAST));
        case 'back': {
            const small = removeObject(picture, box(width, height, ...MAST));
            return isPicture(small) ? widen(small, width - small[0].length) : small;
        }
        case 'seams': {
            const seams = firstSeams(picture, 50);
            return seams && paint(picture, seams);
        }
        case 'widen': return widen(picture, 64);
        case 'index': {
            multisize = indexMap(picture, 128);
            return multisize && resize(picture, multisize, Number(document.getElementById('width').value));
        }
        default: return carveForward(picture, 112);
    }
}

function showResult(result) {
    draw(document.getElementById('result'), result);
    document.getElementById('result-caption').textContent = `${result[0].length} × ${result.length} Pixel`;
}

async function update() {
    const scene = document.getElementById('scene').value;
    document.getElementById('width-label').hidden = scene !== 'index';
    multisize = null;
    if (!lighthouse) {
        try {
            lighthouse = await load('lighthouse.png');
        } catch (e) {
            return say(`${e.message}. Öffne index.html mit »Go Live«.`, true);
        }
    }
    draw(document.getElementById('original'), lighthouse);
    const credit = document.getElementById('credit');
    credit.textContent = 'Das Bild: ';
    const a = document.createElement('a');
    a.href = CREDIT[1];
    a.textContent = CREDIT[0];
    credit.appendChild(a);
    say('Rechnet …', false);
    await new Promise((resolve) => setTimeout(resolve, 20));
    const started = performance.now();
    let result;
    try {
        result = run(scene, copy(lighthouse));
        if (!isPicture(result)) {
            return say(`${NAMES[scene]} gibt noch kein Bild zurück: ein Array von Zeilen, jede ein Array von Farben [r, g, b].`, true);
        }
    } catch (e) {
        return say(`Fehler: ${e.message}.`, true);
    }
    const ms = Math.round(performance.now() - started);
    showResult(result);
    say(`Fertig in ${ms} ms.`, false);
}

document.getElementById('scene').addEventListener('change', update);
document.getElementById('width').addEventListener('input', () => {
    const width = Number(document.getElementById('width').value);
    document.getElementById('width-value').textContent = width;
    if (!multisize) return;
    try {
        const result = resize(lighthouse, multisize, width);
        if (isPicture(result)) showResult(result);
    } catch (e) {
        say(`Fehler: ${e.message}.`, true);
    }
});
update();
