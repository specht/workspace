// Zeigt, was deine Funktionen in tracing.js zeichnen. Hier musst du nichts
// ändern. Das Bild ist 320 × 240 Pixel groß; das Auge steht bei (0, 1.6, -4)
// und schaut in die Szene, ein wenig nach unten.

const W = 320, H = 240;
const EYE = [0, 1.6, -4];
const SKY = [172, 196, 222];

function say(text, problem) {
    const status = document.getElementById('status');
    status.textContent = text;
    status.className = problem ? 'problem' : '';
}

function ray(i, j) {
    const u = (2 * (i + 0.5) / W - 1) * W / H;
    const v = 1 - 2 * (j + 0.5) / H;
    return normalize([u, v - 0.25, 1.6]);
}

// wie Harts »work image«: blau bis 10 Schritte, grün um 50, rot ab 100
function ramp(n) {
    const stops = [[0, [30, 60, 200]], [10, [40, 110, 230]], [50, [40, 190, 80]], [100, [230, 40, 30]]];
    for (let k = 1; k < stops.length; k++) {
        const [a, ca] = stops[k - 1], [b, cb] = stops[k];
        if (n <= b) return ca.map((x, c) => Math.round(x + (cb[c] - x) * (n - a) / (b - a)));
    }
    return stops[stops.length - 1][1];
}

const isNumber = (v) => typeof v === 'number' && Number.isFinite(v);

function draw() {
    const mode = document.getElementById('mode').value;
    const name = document.getElementById('scene').value;
    const distance = { scene, carved, blended, lava }[name];
    const g = document.getElementById('image').getContext('2d');
    const image = g.createImageData(W, H);
    const started = performance.now();
    let hits = 0;
    try {
        for (let j = 0; j < H; j++) {
            for (let i = 0; i < W; i++) {
                const d = ray(i, j);
                let c;
                if (mode === 'steps') {
                    const n = steps(EYE, d, distance);
                    if (!Number.isInteger(n)) return say('steps gibt noch keine ganze Zahl zurück.', true);
                    c = ramp(n);
                } else {
                    const t = trace(EYE, d, distance);
                    if (t !== null && !isNumber(t)) return say('trace gibt noch keine Zahl zurück (und auch nicht null).', true);
                    if (t === null) {
                        c = mode === 'depth' || mode === 'normals' ? [24, 28, 40] : SKY;
                    } else {
                        hits++;
                        const p = add(EYE, scale(d, t));
                        if (mode === 'depth') {
                            const v = Math.round(250 * Math.max(0.08, 1 - t / 12));
                            c = [v, v, v];
                        } else {
                            const n = normal(p, distance);
                            if (!(Array.isArray(n) && n.length === 3 && n.every(isNumber))) return say('normal gibt noch keinen Vektor [x, y, z] zurück.', true);
                            if (mode === 'normals') {
                                c = n.map((x) => Math.round(127.5 + 127.5 * x));
                            } else {
                                let b;
                                if (mode === 'light') {
                                    b = light(p, n, distance);
                                    if (!isNumber(b)) return say('light gibt noch keine Zahl zurück.', true);
                                } else {
                                    const s = softShadow(add(p, scale(n, 0.01)), 4, distance);
                                    if (!isNumber(s)) return say('softShadow gibt noch keine Zahl zurück.', true);
                                    b = 0.2 + 0.8 * Math.max(0, dot(n, LIGHT)) * s;
                                }
                                c = [1, 0.96, 0.9].map((f) => Math.round(255 * Math.min(1, Math.max(0, b)) * f));
                            }
                        }
                    }
                }
                image.data.set([c[0], c[1], c[2], 255], (j * W + i) * 4);
            }
        }
    } catch (e) {
        return say(e.message, true);
    }
    g.putImageData(image, 0, 0);
    const note = hits || mode === 'steps' ? '' : ' Kein Strahl trifft etwas: Gibt trace schon ein t zurück?';
    say(`${mode} von ${name} in ${((performance.now() - started) / 1000).toFixed(1)} s.${note}`, false);
}

document.getElementById('mode').addEventListener('change', draw);
document.getElementById('scene').addEventListener('change', draw);
draw();
