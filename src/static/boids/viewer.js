// Zeigt den Schwarm mit deinen Funktionen aus boids.js. Hier musst du nichts
// ändern. Der Himmel ist 160 × 90 Körperlängen groß.

const WIDTH = 160, HEIGHT = 90, COUNT = 150;
const MAX_SPEED = 0.6, MAX_ACCEL = 0.04;
const canvas = document.getElementById('sky');
const g = canvas.getContext('2d');
const S = canvas.width / WIDTH;
let flock = [], running = true, frames = 0;
// wo die Maus ist, in Körperlängen: dort jagt ein Raubvogel, wenn es flee gibt
let predator = null;

// ein fester Zufall, damit jeder Neustart gleich beginnt
function random(seed) {
    let s = seed;
    return () => { s = (s * 1103515245 + 12345) % 2147483648; return s / 2147483648; };
}

function restart() {
    const r = random(1987);
    flock = Array.from({ length: COUNT }, () => {
        const a = r() * Math.PI * 2;
        return { pos: [r() * WIDTH, r() * HEIGHT], vel: [Math.cos(a) * 0.4, Math.sin(a) * 0.4] };
    });
    frames = 0;
}

function value(id) {
    return Number(document.getElementById(id).value);
}

function say(text, problem) {
    const status = document.getElementById('status');
    status.textContent = text;
    status.className = problem ? 'problem' : '';
}

function isVector(v) {
    return Array.isArray(v) && v.length === 2 && v.every((x) => typeof x === 'number' && Number.isFinite(x));
}

function tick() {
    const s = [value('separation'), value('alignment'), value('cohesion')];
    const radius = value('radius');
    const whole = document.getElementById('global').checked;
    const next = [];
    for (const boid of flock) {
        const near = neighbors(boid, flock, radius);
        if (!Array.isArray(near)) throw new Error('neighbors gibt noch keine Liste zurück.');
        const wishes = [separation(boid, near), alignment(boid, near), cohesion(boid, whole ? flock.filter((o) => o !== boid) : near)];
        const names = ['separation', 'alignment', 'cohesion'];
        wishes.forEach((w, i) => { if (!isVector(w)) throw new Error(`${names[i]} gibt noch keinen Vektor [x, y] zurück.`); });
        // jeder Wunsch höchstens 1 lang, mal seine Stärke und die größte Beschleunigung
        const requests = wishes.map((w, i) => scale(truncate(w, 1), s[i] * MAX_ACCEL));
        if (typeof flee === 'function' && predator) {
            const away = flee(boid, predator, 15);
            if (!isVector(away)) throw new Error('flee gibt noch keinen Vektor [x, y] zurück.');
            requests.unshift(scale(truncate(away, 1), 2 * MAX_ACCEL));
        }
        let accel;
        if (document.getElementById('mode').value === 'combine') {
            accel = combine(requests, MAX_ACCEL);
        } else {
            const total = s[0] + s[1] + s[2];
            const sum = requests.reduce((a, r) => add(a, r), [0, 0]);
            accel = total > 0 ? scale(sum, 1 / total) : [0, 0];
        }
        if (!isVector(accel)) throw new Error('combine gibt noch keinen Vektor [x, y] zurück.');
        const moved = step(boid, accel, MAX_SPEED, WIDTH, HEIGHT);
        if (!moved || !isVector(moved.pos) || !isVector(moved.vel)) throw new Error('step gibt noch keinen Boid { pos, vel } zurück.');
        next.push(moved);
    }
    flock = next;
    frames++;
}

function draw() {
    g.fillStyle = '#10141f';
    g.fillRect(0, 0, canvas.width, canvas.height);
    if (typeof flee === 'function' && predator) {
        g.fillStyle = '#e5484d';
        g.beginPath();
        g.arc(predator[0] * S, predator[1] * S, 7, 0, Math.PI * 2);
        g.fill();
    }
    flock.forEach((b, i) => {
        const a = Math.atan2(b.vel[1], b.vel[0]);
        const x = b.pos[0] * S, y = b.pos[1] * S, c = Math.cos(a), si = Math.sin(a);
        g.fillStyle = i % 10 === 0 ? '#f2c14e' : '#dfe6f3';
        g.beginPath();
        g.moveTo(x + c * 9, y + si * 9);
        g.lineTo(x - c * 5 - si * 4.5, y - si * 5 + c * 4.5);
        g.lineTo(x - c * 5 + si * 4.5, y - si * 5 - c * 4.5);
        g.closePath();
        g.fill();
    });
}

function loop() {
    if (running) {
        try {
            tick();
            say('', false);
        } catch (e) {
            say(e.message, true);
            running = false;
            document.getElementById('pause').textContent = 'Weiter';
        }
    }
    draw();
    requestAnimationFrame(loop);
}

for (const id of ['separation', 'alignment', 'cohesion', 'radius']) {
    const input = document.getElementById(id);
    input.addEventListener('input', () => { document.querySelector(`output[for=${id}]`).textContent = input.value; });
}
canvas.addEventListener('pointermove', (e) => {
    const r = canvas.getBoundingClientRect();
    predator = [(e.clientX - r.left) / r.width * WIDTH, (e.clientY - r.top) / r.height * HEIGHT];
});
canvas.addEventListener('pointerleave', () => { predator = null; });
document.getElementById('restart').addEventListener('click', restart);
document.getElementById('pause').addEventListener('click', (e) => {
    running = !running;
    e.target.textContent = running ? 'Anhalten' : 'Weiter';
});
restart();
loop();
