// Zeigt, was die Funktionen in quantize.js aus dem Foto machen. Hier musst
// du nichts ändern.

const FIXED = [[0, 0, 0], [255, 0, 0], [0, 255, 0], [0, 0, 255],
               [255, 255, 0], [255, 0, 255], [0, 255, 255], [255, 255, 255]];

const CREDITS = {
    'street.png': ['Basile Morin, »Colorful neon street signs in Kabukichō, Shinjuku, Tokyo« (2019), CC BY-SA 4.0, verkleinert',
                   'https://commons.wikimedia.org/wiki/File:Colorful_neon_street_signs_in_Kabukich%C5%8D,_Shinjuku,_Tokyo.jpg'],
    'aurora.png': ['Stephan Sprinz, »Aurora and perseids« (2024), CC BY 4.0, verkleinert',
                   'https://commons.wikimedia.org/wiki/File:Aurora_and_perseids.jpg'],
};

let width = 0, height = 0, pixels = [];

function load(file) {
    const photo = new Image();
    photo.onload = () => {
        width = photo.width;
        height = photo.height;
        const original = document.getElementById('original');
        original.width = width;
        original.height = height;
        const g = original.getContext('2d');
        g.drawImage(photo, 0, 0);
        const data = g.getImageData(0, 0, width, height).data;
        pixels = [];
        for (let i = 0; i < data.length; i += 4) pixels.push([data[i], data[i + 1], data[i + 2]]);
        update();
    };
    photo.src = file;
    const [text, link] = CREDITS[file];
    const credit = document.getElementById('credit');
    credit.textContent = 'Das Original: ';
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

function isColor(c) {
    return Array.isArray(c) && c.length === 3 && c.every((v) => typeof v === 'number' && !Number.isNaN(v));
}

function update() {
    if (pixels.length === 0) return;
    const k = 2 ** Number(document.getElementById('k').value);
    document.getElementById('k-out').textContent = k;
    const method = document.getElementById('method').value;
    const withDither = document.getElementById('dither').checked;
    const started = performance.now();
    let palette, result;
    try {
        if (method === 'fixed') palette = FIXED;
        else if (method === 'popularity') palette = popularity(pixels, k);
        else palette = medianCut(pixels, k);
        const name = method === 'fixed' ? 'die feste Palette' : `${method}(pixels, ${k})`;
        if (!Array.isArray(palette) || palette.length === 0) return say(`${name} gibt noch keine Liste von Farben zurück.`, true);
        if (!palette.every(isColor)) return say(`${name} gibt eine Liste zurück, aber nicht jeder Eintrag ist eine Farbe [r, g, b].`, true);
        result = withDither ? dither(pixels, width, palette) : redraw(pixels, palette);
        const fn = withDither ? 'dither' : 'redraw';
        if (!Array.isArray(result) || result.length !== pixels.length) return say(`${fn} gibt noch nicht für jedes Pixel eine Farbe zurück.`, true);
        if (!result.every(isColor)) return say(`${fn} gibt eine Liste zurück, aber nicht jeder Eintrag ist eine Farbe [r, g, b].`, true);
    } catch (e) {
        const hint = e instanceof RangeError ? ' Bei sehr langen Listen bricht Math.max(...liste) ab; eine Schleife hilft.' : '';
        return say(`Fehler: ${e.message}.${hint}`, true);
    }
    const ms = Math.round(performance.now() - started);

    const canvas = document.getElementById('result');
    canvas.width = width;
    canvas.height = height;
    const g = canvas.getContext('2d');
    const image = g.createImageData(width, height);
    result.forEach((c, i) => image.data.set([c[0], c[1], c[2], 255], i * 4));
    g.putImageData(image, 0, 0);

    const strip = document.getElementById('palette');
    strip.innerHTML = '';
    for (const c of palette) {
        const s = document.createElement('span');
        s.style.background = `rgb(${c[0]}, ${c[1]}, ${c[2]})`;
        s.title = `[${c.map(Math.round).join(', ')}]`;
        strip.appendChild(s);
    }
    document.getElementById('result-caption').textContent =
        `Mit ${palette.length} Farben${withDither ? ' und Dithering' : ''}`;
    say(`${pixels.length.toLocaleString('de-DE')} Pixel in ${ms} ms.`, false);
}

for (const id of ['method', 'k', 'dither']) document.getElementById(id).addEventListener('input', update);
document.getElementById('photo').addEventListener('input', (e) => load(e.target.value));
load(document.getElementById('photo').value);
