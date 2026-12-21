// holds: the value stack past 256 slots and back, and reused after a throw
// unwinds it: a call with 300 spread arguments, recursion 150 deep with
// locals, a throw out of 200 frames caught at the top, then the same calls
// again with the same answers. The corpus seldom grows the stack this far
// or reuses it after a deep unwind; once the heap's cells are mutable (P6),
// a slot the unwind leaves stale shows as a wrong sum here.

const many = [];
for (let i = 0; i < 300; ++i) many.push(i);
function sum(...xs) { let s = 0; for (const x of xs) s += x; return s; }
console.log("spread 300", sum(...many));

function rec(n) { const p = n, q = n * 2, r = n * 3; if (n === 0) return 0; return p + q + r - 5 * n + rec(n - 1) + n; }
console.log("rec 150", rec(150));

// The thrown array is made at the bottom; the arrays each frame made on
// the way down stay reachable from `kept`.
const kept = [];
function thrower(n) { const k = [n, n, n]; kept.push(k); if (n === 0) throw k; return thrower(n - 1); }
try { thrower(200); } catch (e) { console.log("thrown from 200 deep", e.length, e[0], kept.length, kept[0][0], kept[200][2]); }

console.log("spread again", sum(...many), rec(100));
kept[5][1] = -1;
console.log("kept written", kept[5].join(","), kept[6].join(","));

// A throw out of 200 frames again, now through callbacks, then the stack
// once more.
function viaCallback(n) { if (n === 0) throw "callback bottom"; return [n].map(v => viaCallback(v - 1))[0]; }
try { viaCallback(150); } catch (e) { console.log("caught", e); }
console.log("third time", sum(...many), rec(150));
