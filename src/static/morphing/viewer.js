// Zeigt, was deine Funktionen in morph.js aus den beiden Gesichtern machen.
// Hier musst du nichts ändern. Die Gesichter sind erzeugt, die Menschen
// darauf gibt es nicht.

const A = 1, B = 2, P = 0.5, SIZE = 256;
const COLORS = ['#e5484d', '#f2a30f', '#2fb36d', '#2b8be6', '#9b5de5', '#e05ab2'];
let faceA, faceB, lines;

function pixelsOf(image) {
    const c = document.createElement('canvas');
    c.width = SIZE; c.height = SIZE;
    const g = c.getContext('2d');
    g.drawImage(image, 0, 0, SIZE, SIZE);
    const d = g.getImageData(0, 0, SIZE, SIZE).data;
    const out = [];
    for (let i = 0; i < d.length; i += 4) out.push([d[i], d[i + 1], d[i + 2]]);
    return out;
}

function loadImage(src) {
    return new Promise((resolve, reject) => {
        const image = new Image();
        image.onload = () => resolve(image);
        image.onerror = () => reject(new Error(`${src} nicht gefunden`));
        image.src = src;
    });
}

function say(text, problem) {
    const status = document.getElementById('status');
    status.textContent = text;
    status.className = problem ? 'problem' : '';
}

function paint(id, colors, lineSet) {
    const g = document.getElementById(id).getContext('2d');
    const image = g.createImageData(SIZE, SIZE);
    colors.forEach((c, i) => image.data.set([c[0], c[1], c[2], 255], i * 4));
    g.putImageData(image, 0, 0);
    if (lineSet && document.getElementById('lines').checked) {
        g.lineWidth = 1.5;
        lineSet.forEach(([p, q], i) => {
            g.strokeStyle = COLORS[i % COLORS.length];
            g.beginPath(); g.moveTo(p[0], p[1]); g.lineTo(q[0], q[1]); g.stroke();
            g.fillStyle = g.strokeStyle;
            g.beginPath(); g.arc(q[0], q[1], 2, 0, Math.PI * 2); g.fill();
        });
    }
}

function isPoint(v) {
    return Array.isArray(v) && v.length === 2 && v.every((x) => typeof x === 'number' && Number.isFinite(x));
}

function draw() {
    const t = Number(document.getElementById('t').value);
    const mode = document.getElementById('mode').value;
    document.getElementById('t-out').textContent = t.toFixed(2);
    paint('a', faceA, lines.a);
    paint('b', faceB, lines.b);
    const started = performance.now();
    const sample = (face, pt) => face[Math.min(SIZE - 1, Math.max(0, Math.round(pt[1]))) * SIZE + Math.min(SIZE - 1, Math.max(0, Math.round(pt[0])))];
    try {
        let lt = null;
        if (mode !== 'fade') {
            lt = interpolateLines(lines.a, lines.b, t);
            if (!Array.isArray(lt) || lt.length !== lines.a.length) return say('interpolateLines gibt noch nicht für jede Linie eine Linie zurück.', true);
        }
        const out = [];
        for (let y = 0; y < SIZE; y++) {
            for (let x = 0; x < SIZE; x++) {
                let c;
                if (mode === 'fade') {
                    c = blend(faceA[y * SIZE + x], faceB[y * SIZE + x], t);
                } else {
                    const xa = warpPoint([x, y], lt, lines.a, A, B, P);
                    if (!isPoint(xa)) return say(`warpPoint gibt für (${x}, ${y}) noch keinen Punkt [x, y] zurück.`, true);
                    if (mode === 'warp') c = sample(faceA, xa);
                    else c = blend(sample(faceA, xa), sample(faceB, warpPoint([x, y], lt, lines.b, A, B, P)), t);
                }
                if (!Array.isArray(c) || c.length !== 3) return say(`blend gibt für (${x}, ${y}) noch keine Farbe zurück.`, true);
                out.push(c);
            }
        }
        paint('result', out, lt);
    } catch (e) {
        return say(`Fehler: ${e.message}`, true);
    }
    document.getElementById('caption').textContent = { morph: 'Morph', warp: 'Das erste Gesicht, verbogen', fade: 'Überblendet' }[mode] + ` bei t = ${t.toFixed(2)}`;
    say(`${SIZE * SIZE} Pixel in ${Math.round(performance.now() - started)} ms.`, false);
}

async function start() {
    try {
        const [a, b, response] = await Promise.all([loadImage('face-a.png'), loadImage('face-b.png'), fetch('lines.json')]);
        lines = await response.json();
        faceA = pixelsOf(a);
        faceB = pixelsOf(b);
    } catch (e) {
        return say(`${e.message}. Öffne die Seite mit »Go Live«.`, true);
    }
    // t rechnet erst beim Loslassen neu: ein Bild dauert gut eine Sekunde
    document.getElementById('t').addEventListener('input', (e) => { document.getElementById('t-out').textContent = Number(e.target.value).toFixed(2); });
    document.getElementById('t').addEventListener('change', draw);
    for (const id of ['mode', 'lines']) document.getElementById(id).addEventListener('input', draw);
    draw();
}
start();
