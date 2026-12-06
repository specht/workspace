// Zeigt, was deine Funktionen in textures.js zeichnen: x und y von 0 bis 6,
// 400 × 400 Pixel. Hier musst du nichts ändern.

const SIZE = 400;
const PIXEL = 6 / SIZE;
const gray = (v) => [v * 255, v * 255, v * 255];
const TEXTURES = {
    noise: (x, y) => gray(0.5 + 0.5 * noise(x, y)),
    fractal: (x, y) => gray(0.5 + 0.5 * fractal(x, y, 6)),
    turbulence: (x, y) => gray(turbulence(x, y, PIXEL)),
    boringMarble: (x, y) => boringMarble(x, y),
    marble: (x, y) => marble(x, y, PIXEL),
    clouds: (x, y) => clouds(x, y, PIXEL),
    corona: (x, y) => corona(x, y, PIXEL),
};

function say(text, problem) {
    const status = document.getElementById('status');
    status.textContent = text;
    status.className = problem ? 'problem' : '';
}

function draw() {
    const name = document.getElementById('texture').value;
    const g = document.getElementById('result').getContext('2d');
    const image = g.createImageData(SIZE, SIZE);
    const started = performance.now();
    try {
        for (let py = 0; py < SIZE; py++) {
            for (let px = 0; px < SIZE; px++) {
                const c = TEXTURES[name](px * PIXEL, py * PIXEL);
                if (!Array.isArray(c) || c.length !== 3 || c.some((v) => typeof v !== 'number' || Number.isNaN(v))) {
                    return say(`${name} gibt für (${(px * PIXEL).toFixed(3)}, ${(py * PIXEL).toFixed(3)}) noch keine Farbe zurück.`, true);
                }
                image.data.set([c[0], c[1], c[2], 255], (py * SIZE + px) * 4);
            }
        }
    } catch (e) {
        return say(`Fehler: ${e.message}`, true);
    }
    g.putImageData(image, 0, 0);
    say(`${name} in ${Math.round(performance.now() - started)} ms.`, false);
}

document.getElementById('texture').addEventListener('input', draw);
draw();
