// Zeigt, was die Funktionen in quilting.js aus einem Beispiel machen. Hier
// musst du nichts ändern. Alles wird doppelt so groß gezeigt, damit man die
// Pixel sieht.

const CREDITS = {
    'bricks.png': ['Marek Ślusarczyk (Tupungato), »Red brick wall background« (2008), CC BY 3.0, verkleinert',
                   'https://commons.wikimedia.org/wiki/File:087_Red_brick_wall_background,_brick_wall_texture_free_photo_with_attribution.jpg'],
    'pebbles.png': ['Quim Gil, »Pebbles in Rethymno’s beach« (2015), CC0, verkleinert',
                    'https://commons.wikimedia.org/wiki/File:Pebbles_in_Rethymno%27s_beach.jpg'],
    'coffee.png': ['Andreas Poike, »Roasted coffee beans« (2014), CC BY 2.0, verkleinert',
                   'https://commons.wikimedia.org/wiki/File:Roasted_coffee_beans_(14562943389).jpg'],
};
const SIZES = { 'bricks.png': 24, 'pebbles.png': 20, 'coffee.png': 16 };
const SCALE = 2;

let sample = [];

function draw(canvas, rows, copies) {
    const height = rows.length, width = rows[0].length;
    const small = document.createElement('canvas');
    small.width = width * copies;
    small.height = height * copies;
    const image = small.getContext('2d').createImageData(small.width, small.height);
    for (let y = 0; y < small.height; y++) {
        for (let x = 0; x < small.width; x++) {
            const c = rows[y % height][x % width];
            image.data.set([c[0], c[1], c[2], 255], (y * small.width + x) * 4);
        }
    }
    small.getContext('2d').putImageData(image, 0, 0);
    canvas.width = small.width * SCALE;
    canvas.height = small.height * SCALE;
    const g = canvas.getContext('2d');
    g.imageSmoothingEnabled = false;
    g.drawImage(small, 0, 0, canvas.width, canvas.height);
}

function load(file) {
    const photo = new Image();
    photo.onload = () => {
        const c = document.createElement('canvas');
        c.width = photo.width;
        c.height = photo.height;
        const g = c.getContext('2d');
        g.drawImage(photo, 0, 0);
        const data = g.getImageData(0, 0, photo.width, photo.height).data;
        sample = [];
        for (let y = 0; y < photo.height; y++) {
            const row = [];
            for (let x = 0; x < photo.width; x++) {
                const i = (y * photo.width + x) * 4;
                row.push([data[i], data[i + 1], data[i + 2]]);
            }
            sample.push(row);
        }
        draw(document.getElementById('original'), sample, 1);
        update();
    };
    photo.src = file;
    const [text, link] = CREDITS[file];
    const credit = document.getElementById('credit');
    credit.textContent = 'Das Beispiel: ';
    const a = document.createElement('a');
    a.href = link;
    a.textContent = text;
    credit.appendChild(a);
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

function update() {
    if (sample.length === 0) return;
    const mode = document.getElementById('mode').value;
    const size = Number(document.getElementById('size').value);
    const count = Number(document.getElementById('count').value);
    const overlap = Math.max(2, Math.floor(size / 6));
    seed(Number(document.getElementById('number').value));
    const started = performance.now();
    let result;
    try {
        if (mode === 'random') {
            result = blank(count * size, count * size);
            const corners = positions(sample, size, 1);
            for (let r = 0; r < count; r++) {
                for (let c = 0; c < count; c++) {
                    const p = pick(corners);
                    paste(result, r * size, c * size, block(sample, p[0], p[1], size));
                }
            }
        } else if (mode === 'quilt') {
            result = quilt(sample, size, overlap, count, count);
        } else {
            result = quiltSeamless(sample, size, overlap, count, count);
        }
        const name = mode === 'random' ? 'block' : mode === 'quilt' ? 'quilt' : 'quiltSeamless';
        if (!isPicture(result)) return say(`${name} gibt noch kein Bild zurück: ein Array von Zeilen, jede ein Array von Farben [r, g, b].`, true);
    } catch (e) {
        return say(`Fehler: ${e.message}.`, true);
    }
    const ms = Math.round(performance.now() - started);
    const copies = document.getElementById('tiles').checked ? 2 : 1;
    draw(document.getElementById('result'), result, copies);
    document.getElementById('result-caption').textContent =
        `${result[0].length} × ${result.length} Pixel aus Blöcken mit ${size} Pixeln, Überlappung ${overlap}` +
        (copies === 2 ? ', zwei mal zwei nebeneinander' : '');
    say(`Fertig in ${ms} ms.`, false);
}

for (const id of ['mode', 'size', 'count', 'number', 'tiles']) document.getElementById(id).addEventListener('change', update);
document.getElementById('sample').addEventListener('change', (e) => {
    document.getElementById('size').value = SIZES[e.target.value];
    load(e.target.value);
});
load(document.getElementById('sample').value);
