// Ein Schwarm aus Boids: alle Funktionen fertig, nach Craig Reynolds,
// »Flocks, Herds, and Schools: A Distributed Behavioral Model« (SIGGRAPH
// 1987), in zwei statt drei Dimensionen. Ein Boid ist { pos: [x, y],
// vel: [x, y] }, gemessen in Körperlängen, wie bei Reynolds.

// Gegeben: Rechnen mit Vektoren [x, y]
function add(a, b) { return [a[0] + b[0], a[1] + b[1]]; }
function sub(a, b) { return [a[0] - b[0], a[1] - b[1]]; }
function scale(v, s) { return [v[0] * s, v[1] * s]; }
function length(v) { return Math.hypot(v[0], v[1]); }

// Ab hier schreibst du.

// die anderen Boids, die näher als radius liegen, in der Reihenfolge des Schwarms
function neighbors(boid, flock, radius) {
    return flock.filter((other) => other !== boid && length(sub(other.pos, boid.pos)) < radius);
}

// Collision Avoidance: jeder Nachbar schiebt weg, mit der Stärke 1 / d²
function separation(boid, near) {
    let push = [0, 0];
    for (const other of near) {
        const away = sub(boid.pos, other.pos);
        const d = length(away);
        push = add(push, scale(away, 1 / (d * d * d)));
    }
    return push;
}

// Velocity Matching: die mittlere Geschwindigkeit der Nachbarn minus die eigene
function alignment(boid, near) {
    if (near.length === 0) return [0, 0];
    let sum = [0, 0];
    for (const other of near) sum = add(sum, other.vel);
    return sub(scale(sum, 1 / near.length), boid.vel);
}

// Flock Centering: die Mitte der Nachbarn minus die eigene Lage
function cohesion(boid, near) {
    if (near.length === 0) return [0, 0];
    let sum = [0, 0];
    for (const other of near) sum = add(sum, other.pos);
    return sub(scale(sum, 1 / near.length), boid.pos);
}

// ein Vektor, höchstens max lang, in derselben Richtung
function truncate(v, max) {
    const l = length(v);
    return l > max ? scale(v, max / l) : v;
}

// Prioritized acceleration allocation: die Wünsche der Reihe nach, bis ihre
// Längen zusammen maxAccel erreichen; der letzte wird gekürzt
function combine(requests, maxAccel) {
    let accel = [0, 0], used = 0;
    for (const r of requests) {
        const m = length(r);
        if (used + m > maxAccel) {
            if (m > 0) accel = add(accel, scale(r, (maxAccel - used) / m));
            break;
        }
        accel = add(accel, r);
        used += m;
    }
    return accel;
}

// ein Schritt: schneller werden, Höchstgeschwindigkeit, weiterfliegen, am Rand
// auf der anderen Seite wieder herein
function step(boid, accel, maxSpeed, width, height) {
    const vel = truncate(add(boid.vel, accel), maxSpeed);
    const pos = add(boid.pos, vel);
    return { pos: [((pos[0] % width) + width) % width, ((pos[1] % height) + height) % height], vel };
}

// Üben und knobeln: ein Raubvogel bei predator schiebt weg wie ein Nachbar
function flee(boid, predator, radius) {
    const away = sub(boid.pos, predator);
    const d = length(away);
    return d < radius ? scale(away, 1 / (d * d * d)) : [0, 0];
}
