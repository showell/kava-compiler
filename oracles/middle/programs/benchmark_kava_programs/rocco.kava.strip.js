// arguments: 2 63 1000
// rocco.kava: the rocco race's kava contestant (benchmark_races/rocco/README.md),
// a port of roc-js-interpreter's benchmark_roc_programs/rocco.roc and the
// three Rocco files it imports (RoccoVector.roc, RoccoRotation.roc and
// RoccoPose.roc: Rocco's packages/linalg/ Vec3, Quat and Pose, in F64). A
// frame's 3D math from Rocco, Braeden Foster's game engine: NODES poses in a
// binary tree (node i's parent is node (i - 1) // 2) and POINTS points, run
// ROUNDS frames. A frame turns each node's local rotation by its spin and
// normalises it, composes every world pose from its parent's, takes
// `between` from each node's position's direction to its turned axis, and
// moves every point to the world. The checksum is the sum of every
// between's four components and every world point's three, times a
// million, truncated. Every operation is + - * /, Math.sqrt or Math.abs, so
// it is the Roc program's checksum bit for bit.
// The sizes are the run's arguments, ROUNDS, NODES and POINTS, in
// rocco.roc's order, so no compiler knows them before the run; with none,
// the run is the full size.
//
// The Roc's names, a module's name before its routine's (RoccoVector.add
// is vectorAdd), and its records: a vector and a rotation are records of
// numbers (Roc's F64), a pose a record of the two, the poses an array of
// records (Roc's List(Pose)). The seed, the sizes and the counters are i64
// (Roc's U64; every value stays below 2^53). Every record parameter is
// `lent`, since each routine only reads it, and each routine whose result
// is stored in an array or in another routine's result says `own`. An
// item of the pose arrays is lent to the routine that reads it,
// `f(lent worlds[k])` (docs/ITEM_LOANS.md, part B), so the frame's four
// steps each read their poses in a small routine of their own.

const ROUNDS = 60000;
const NODES = 63;
const POINTS = 1000;

// ── RoccoVector.roc ─────────────────────────────────────────────────────

// A point or a direction in 3D.


function vectorAdd(left, right) {
  return { x: left.x + right.x, y: left.y + right.y, z: left.z + right.z };
}

function vectorScale(vector, factor) {
  return { x: vector.x * factor, y: vector.y * factor, z: vector.z * factor };
}

function vectorDot(left, right) {
  return left.x * right.x + left.y * right.y + left.z * right.z;
}

// Right-handed: the cross of x and y is z.
function vectorCross(left, right) {
  return {
    x: left.y * right.z - left.z * right.y,
    y: left.z * right.x - left.x * right.z,
    z: left.x * right.y - left.y * right.x,
  };
}

function vectorLength(vector) {
  return Math.sqrt(vectorDot(vector, vector));
}

// Length 1 in the same direction; zero stays zero.
function vectorNormalize(vector) {
  const size = vectorLength(vector);
  if (size === 0) {
    return { x: 0, y: 0, z: 0 };
  } else {
    return vectorScale(vector, 1 / size);
  }
}

// ── RoccoRotation.roc ───────────────────────────────────────────────────

// A rotation as a unit quaternion.


// The two turns as one: `inner` first, then `outer`.
function rotationMultiply(outer, inner) {
  return {
    x: outer.w * inner.x + outer.x * inner.w + outer.y * inner.z - outer.z * inner.y,
    y: outer.w * inner.y - outer.x * inner.z + outer.y * inner.w + outer.z * inner.x,
    z: outer.w * inner.z + outer.x * inner.y - outer.y * inner.x + outer.z * inner.w,
    w: outer.w * inner.w - outer.x * inner.x - outer.y * inner.y - outer.z * inner.z,
  };
}

// The shortest turn that sends `from` to `to`, both unit length.
function rotationBetween(from, to) {
  const scalar = 1 + vectorDot(from, to);
  if (scalar < 0.000001) {
    const side = Math.abs(from.x) < 0.9 ? { x: 1, y: 0, z: 0 } : { x: 0, y: 0, z: 1 };
    const axis = vectorNormalize(vectorCross(from, side));
    return { x: axis.x, y: axis.y, z: axis.z, w: 0 };
  } else {
    const crossed = vectorCross(from, to);
    // Rocco's one sum, left to right, its first three terms named.
    const crossedSquared = crossed.x * crossed.x + crossed.y * crossed.y + crossed.z * crossed.z;
    const norm = Math.sqrt(crossedSquared + scalar * scalar);
    return { x: crossed.x / norm, y: crossed.y / norm, z: crossed.z / norm, w: scalar / norm };
  }
}

// Turns `vector` by `turn`, which must be unit length.
function rotationRotate(vector, turn) {
  const axisPart = { x: turn.x, y: turn.y, z: turn.z };
  const twiceCross = vectorScale(vectorCross(axisPart, vector), 2);
  return vectorAdd(vector, vectorAdd(vectorScale(twiceCross, turn.w), vectorCross(axisPart, twiceCross)));
}

// ── RoccoPose.roc ───────────────────────────────────────────────────────

// A position and a rotation.


// The world pose of `local`, given in the space of `parent`.
function poseCompose(parent, local) {
  return {
    position: vectorAdd(parent.position, rotationRotate(local.position, parent.rotation)),
    rotation: rotationMultiply(parent.rotation, local.rotation),
  };
}

// ── rocco.roc ───────────────────────────────────────────────────────────

// The Park-Miller generator's modulus: every product is below 2^46.
const MODULUS = 2147483647;

function nextSeed(seed) {
  return (seed * 16807) % MODULUS;
}

// A seed as a number from -1 up to 1.
function unitOf(seed) {
  return (seed) / 1073741823.5 - 1;
}

// Not Rocco's: vectorNormalize's shape over a rotation's four components.
function normalizedTurn(turn) {
  const length = Math.sqrt(turn.x * turn.x + turn.y * turn.y + turn.z * turn.z + turn.w * turn.w);
  if (length === 0) {
    return { x: 0, y: 0, z: 0, w: 1 };
  } else {
    return { x: turn.x / length, y: turn.y / length, z: turn.z / length, w: turn.w / length };
  }
}

// The scene's four arrays: each node's local pose, its spin and its axis,
// and every point.


// The next `count` numbers of the generator from `seed`, and the seed after.


function draws(seed, count) {
  let next = seed;
  const numbers = [];
  for (let k = 0; k < count; k++) {
    next = nextSeed(next);
    numbers.push(unitOf(next));
  }
  return { numbers: numbers, seed: next };
}

function vectorAt(numbers, place) {
  return { x: numbers[place], y: numbers[place + 1], z: numbers[place + 2] };
}

function scene(nodes, pointCount) {
  let seed = 20261128;
  const locals = [];
  const spins = [];
  const axes = [];
  const points = [];
  for (let i = 0; i < nodes; i++) {
    const drawn = draws(seed, 15);
    seed = drawn.seed;
    const position = vectorAt(drawn.numbers, 0);
    const from = vectorNormalize(vectorAt(drawn.numbers, 3));
    const to = vectorNormalize(vectorAt(drawn.numbers, 6));
    locals.push({ position: position, rotation: rotationBetween(from, to) });
    const nudge = vectorScale(vectorAt(drawn.numbers, 9), 0.05);
    const nudged = vectorNormalize(vectorAdd(to, nudge));
    spins.push(rotationBetween(to, nudged));
    axes.push(vectorNormalize(vectorAt(drawn.numbers, 12)));
  }
  for (let j = 0; j < pointCount; j++) {
    const drawn = draws(seed, 3);
    seed = drawn.seed;
    points.push(vectorAt(drawn.numbers, 0));
  }
  return { locals: locals, spins: spins, axes: axes, points: points };
}

// A pose's copy: Roc copies a pose wherever it puts one.
function copied(pose) {
  return {
    position: { x: pose.position.x, y: pose.position.y, z: pose.position.z },
    rotation: { x: pose.rotation.x, y: pose.rotation.y, z: pose.rotation.z, w: pose.rotation.w },
  };
}

// Step A of a frame: `local` turned by its spin and normalised, its
// position kept.
function turned(local, spin) {
  return {
    position: { x: local.position.x, y: local.position.y, z: local.position.z },
    rotation: normalizedTurn(rotationMultiply(local.rotation, spin)),
  };
}

// Step C: the turn from the world position's direction to the axis turned
// by the world rotation.
function worldTurn(world, axis) {
  return rotationBetween(vectorNormalize(world.position), rotationRotate(axis, world.rotation));
}

// Step D: a point moved to the world.
function movedPoint(world, point) {
  return vectorAdd(world.position, rotationRotate(point, world.rotation));
}

// One frame: the locals turned, the world poses composed, and what the
// round adds to the checksum, which starts at 0 each frame. The locals and
// the worlds are changed in place, as rocco.roc's `List.set` changes its
// lists, each the one reference to its list; the scene is only read.
function frame(locals, worlds, given, nodes, points) {
  let sum = 0;
  for (let i = 0; i < nodes; i++) {
    locals[i] = turned(locals[i], given.spins[i]);
  }
  worlds[0] = copied(locals[0]);
  for (let i = 1; i < nodes; i++) {
    worlds[i] = poseCompose(worlds[Math.trunc((i - 1) / ( 2))], locals[i]);
  }
  for (let i = 0; i < nodes; i++) {
    const turn = worldTurn(worlds[i], given.axes[i]);
    sum = sum + turn.x + turn.y + turn.z + turn.w;
  }
  for (let j = 0; j < points; j++) {
    const moved = movedPoint(worlds[j % nodes], given.points[j]);
    sum = sum + moved.x + moved.y + moved.z;
  }
  return sum;
}

// A size from the run's arguments, read whole: `toI64` of a fraction or NaN
// traps, as Roc's `U64.from_str` crashes (Number also takes `1e3`, `0x10`
// and spaces, which U64.from_str refuses). Below 1, Roc crashes with its
// usage line; typed KavaScript can't exit, so the run prints the line and
// runs no frame (main, below).
function sizeGiven(place, full) {
  return process.argv.length > 2 + place ? (Number(process.argv[2 + place])) : full;
}

function main() {
  const rounds = sizeGiven(0, ROUNDS);
  const nodes = sizeGiven(1, NODES);
  const points = sizeGiven(2, POINTS);
  if (rounds < 1 || nodes < 1 || points < 1) {
    console.log("usage: rocco ROUNDS NODES POINTS, each at least 1");
    return;
  }
  const made = scene(nodes, points);
  // The worlds start as the locals' copies, as rocco.roc's start as the
  // locals' list, which its first frame's `set` copies.
  const locals = [];
  const worlds = [];
  for (let i = 0; i < nodes; i++) {
    locals.push(copied(made.locals[i]));
    worlds.push(copied(made.locals[i]));
  }
  let sum = 0;
  for (let r = 0; r < rounds; r++) {
    sum = sum + frame(locals, worlds, made, nodes, points);
  }
  // Truncated toward zero, as Roc's to_i64_wrap: far below 2^53 here.
  const checksum = (Math.trunc(sum * 1000000));
  console.log(`${rounds} rounds of ${nodes} nodes and ${points} points`);
  console.log(`checksum ${checksum}`);
}

main();
