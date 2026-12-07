// Zeigt, was die Funktionen in poisson.js aus einem Bild machen. Hier musst
// du nichts ändern. Alles wird doppelt so groß gezeigt, damit man die Pixel
// sieht.

const CREDITS = {
    'lake.png': ['Kenny Muir, »Jokulsarlon lake, Iceland« (2006), CC BY 2.0, verkleinert',
                 'https://commons.wikimedia.org/wiki/File:Jokulsarlon_lake,_Iceland.jpg'],
    'balloon.png': ['Tomascastelazo, »Hot air balloon and moon« (2011), CC BY-SA 3.0, verkleinert',
                    'https://commons.wikimedia.org/wiki/File:Hot_air_balloon_and_moon.jpg'],
    'phone-box.png': ['David Hillas, »Red Telephone Box in Bridge Street, Chester« (2019), CC BY-SA 2.0, verkleinert',
                      'https://commons.wikimedia.org/wiki/File:Red_Telephone_Box_in_Bridge_Street,_Chester_-_geograph.org.uk_-_6368287.jpg'],
    'bricks.png': ['Marek Ślusarczyk (Tupungato), »Red brick wall background« (2008), CC BY 3.0, verkleinert',
                   'https://commons.wikimedia.org/wiki/File:087_Red_brick_wall_background,_brick_wall_texture_free_photo_with_attribution.jpg'],
    'coffee.png': ['Andreas Poike, »Roasted coffee beans« (2014), CC BY 2.0, verkleinert',
                   'https://commons.wikimedia.org/wiki/File:Roasted_coffee_beans_(14562943389).jpg'],
};
const FILES = {
    moon: ['balloon.png'], floe: ['lake.png'], water: ['lake.png'], paste: ['lake.png', 'hot-air-balloon.png'],
    balloon: ['lake.png', 'hot-air-balloon.png'], text: ['bricks.png', 'text.png'], mixed: ['bricks.png', 'text.png'],
    decolor: ['phone-box.png'], repeat: ['coffee.png'], tile: ['coffee.png'],
};
const NAMES = {
    moon: 'fill', floe: 'fill', water: 'clone', balloon: 'clone', text: 'clone', mixed: 'cloneMixed',
    decolor: 'decolor', tile: 'tileable',
};
const SCALE = 2;
const pictures = {};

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
        if (pictures[file]) return resolve(pictures[file]);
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
            pictures[file] = rows;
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

function repeat(rows) {
    const height = rows.length, width = rows[0].length;
    return Array.from({ length: 2 * height }, (_, y) =>
        Array.from({ length: 2 * width }, (_, x) => rows[y % height][x % width]));
}

function balloonScene(lake, balloon) {
    const src = copy(lake);
    for (let i = 0; i < 60; i++) {
        for (let j = 0; j < 60; j++) src[8 + i][230 + j] = balloon[i][j];
    }
    return [copy(lake), src, ellipse(320, 200, 260, 39, 24, 27)];
}

function run(scene, [a, b]) {
    switch (scene) {
        case 'moon': return fill(copy(a), ellipse(224, 175, 177, 45, 18, 18));
        case 'floe': return fill(copy(a), ellipse(320, 200, 175, 121, 30, 9));
        case 'water': {
            const beside = a.map((row) => row.map((_, x) => row[Math.max(0, x - 50)]));
            return clone(copy(a), beside, ellipse(320, 200, 175, 121, 30, 9));
        }
        case 'paste': {
            const [lake, src, mask] = balloonScene(a, b);
            return lake.map((row, y) => row.map((c, x) => (mask[y][x] ? src[y][x] : c)));
        }
        case 'balloon': return clone(...balloonScene(a, b));
        case 'text': return clone(copy(a), copy(b), box(240, 160, 24, 56, 215, 103));
        case 'mixed': return cloneMixed(copy(a), copy(b), box(240, 160, 24, 56, 215, 103));
        case 'decolor': return decolor(copy(a), ellipse(224, 168, 112, 84, 34, 80));
        case 'repeat': return repeat(a);
        default: {
            const tile = tileable(copy(a));
            return isPicture(tile) ? repeat(tile) : tile;
        }
    }
}

async function update() {
    const scene = document.getElementById('scene').value;
    const files = FILES[scene];
    let inputs;
    try {
        inputs = await Promise.all(files.map(load));
    } catch (e) {
        return say(`${e.message}. Öffne index.html mit »Go Live«.`, true);
    }
    draw(document.getElementById('original'), inputs[0]);
    const [text, link] = CREDITS[files[0]];
    const credit = document.getElementById('credit');
    credit.textContent = 'Das Bild: ';
    const a = document.createElement('a');
    a.href = link;
    a.textContent = text;
    credit.appendChild(a);
    say('Rechnet …', false);
    await new Promise((resolve) => setTimeout(resolve, 20));
    const started = performance.now();
    let result;
    try {
        result = run(scene, inputs);
        if (!isPicture(result)) {
            return say(`${NAMES[scene]} gibt noch kein Bild zurück: ein Array von Zeilen, jede ein Array von Farben [r, g, b].`, true);
        }
    } catch (e) {
        return say(`Fehler: ${e.message}.`, true);
    }
    const ms = Math.round(performance.now() - started);
    draw(document.getElementById('result'), result);
    document.getElementById('result-caption').textContent = `${result[0].length} × ${result.length} Pixel`;
    say(`Fertig in ${ms} ms.`, false);
}

document.getElementById('scene').addEventListener('change', update);
update();
