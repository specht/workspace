// Ein Schwarm aus Boids: die Vorlage, nach Craig Reynolds,
// »Flocks, Herds, and Schools: A Distributed Behavioral Model« (SIGGRAPH
// 1987), in zwei statt drei Dimensionen. Ein Boid ist { pos: [x, y],
// vel: [x, y] }, gemessen in Körperlängen, wie bei Reynolds.

// Gegeben: Rechnen mit Vektoren [x, y]
function add(a, b) { return [a[0] + b[0], a[1] + b[1]]; }
function sub(a, b) { return [a[0] - b[0], a[1] - b[1]]; }
function scale(v, s) { return [v[0] * s, v[1] * s]; }
function length(v) { return Math.hypot(v[0], v[1]); }

// Ab hier schreibst du.

function neighbors(boid, flock, radius) {
}

function separation(boid, near) {
}

function alignment(boid, near) {
}

function cohesion(boid, near) {
}

function truncate(v, max) {
}

function combine(requests, maxAccel) {
}

function step(boid, accel, maxSpeed, width, height) {
}
