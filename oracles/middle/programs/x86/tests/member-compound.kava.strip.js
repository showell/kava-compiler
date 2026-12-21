// The compound assignments of a member, `o.k += e` and `a[i] -= e` and the
// rest, each a statement of its own: the member written, on whole and
// fractional numbers, by a name and by a computed key.
const o = { n: 6, f: 0.5, s: "a" };
o.n += 4;
o.n -= 1;
o.n *= 3;
const n0 = o.n;
o.n /= 9;
const n1 = o.n;
o.n %= 2;
console.log(`${n0} ${n1} ${n1} ${o.n} ${o.n}`);
o.n = 9;
o.n |= 6;
const ored = o.n;
o.n &= 12;
const anded = o.n;
o.n ^= 5;
const xored = o.n;
o.n <<= 2;
const shifted = o.n;
o.n >>= 1;
console.log(`${ored} ${anded} ${xored} ${shifted} ${o.n}`);
o.f += 1;
const f0 = o.f;
o.f *= 2;
const f1 = o.f;
o.f -= 0.25;
console.log(`${f0 === 1.5} ${f1 === 3} ${f1} ${o.f === 2.75}`);
o.s += "b";
o.s += 1;
console.log(`${o.s} ${o.n} ${o.s}`);

const a = [1, 2, 0.5];
const i = 1;
a[0] += 10;
a[i] *= 7;
a[2] += a[2];
const shownA = `${a}`;
a[i] -= 4;
a[0] %= 4;
console.log(`${shownA} ${a[i]} ${a[0]} ${a}`);
a[2] -= 0.25;
const a2 = a[2];
a[2] += 0.25;
console.log(`${a2 === 0.75} ${a[2] === 1}`);

const totals = { red: 0, blue: 0 };
for (const [colour, n] of [["red", 2], ["blue", 3], ["red", 5]]) totals[colour] += n;
console.log(`${totals}`);

const counter = { hits: 0 };
for (let k = 0; k < 5; ++k) counter.hits += k;
const hits = counter.hits;
counter.hits += counter.hits;
console.log(`${hits} ${counter.hits}`);
