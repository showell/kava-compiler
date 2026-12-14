// holds: a throw out of a callback builtin's callback (sort's comparator,
// map, reduce with a finally, Map's forEach, findLast, forEach in a timer),
// caught outside the builtin, and what the heap holds after it: a write the
// callback made before it threw stays, the array it ran over is whole and
// usable. The corpus barely throws out of a callback; when the heap's cells
// become mutable (P6), a write the unwind loses or undoes shows here.

// 1. a throw from a sort comparator, caught outside the sort
const a = [5, 3, 9, 1, 7];
let calls = 0;
try {
  a.sort((x, y) => { calls++; if (calls === 3) throw new Error("cmp"); return x - y; });
} catch (e) {
  console.log("caught sort", e.message, calls);
}
console.log("after sort", a.length, a.slice().sort((x, y) => x - y).join(","));

// 2. a throw from map's callback 50 calls deep, caught outside; then the
// stack used again
function deep(n) { if (n === 0) throw "bottom"; return [n].map(v => deep(v - 1))[0]; }
try { deep(50); } catch (e) { console.log("caught deep", e); }
const after = [1, 2, 3].map(v => v * 10);
console.log("map after", after.join(","));

// 3. a finally inside a reduce callback, the throw caught outside the reduce
const log = [];
try {
  [1, 2, 3].reduce((acc, v) => {
    try { if (v === 2) throw "two"; return acc + v; }
    finally { log.push("f" + v); }
  }, 0);
} catch (e) { log.push("outer " + e); }
console.log(log.join(" "));

// 4. writes a callback made before it threw stay written
const seen = [];
const box = { hits: 0 };
try {
  [10, 20, 30, 40].forEach(v => {
    seen.push(v);
    box.hits = box.hits + 1;
    if (v === 30) throw "stop at " + v;
  });
} catch (e) { console.log(e, seen.join(","), box.hits); }
seen.push(99);
console.log("seen after", seen.join(","), seen.length);

// 5. a callback throw through Map's forEach and findLast
const m = new Map([[1, "a"], [2, "b"]]);
try { m.forEach((v, k) => { m.set(k, v + v); if (k === 2) throw "map " + v; }); } catch (e) { console.log(e); }
console.log("map now", m.get(1), m.get(2), m.size);
try { [1, 2, 3].findLast(v => { if (v === 2) throw "fl"; return false; }); } catch (e) { console.log(e); }

// 6. a timer whose callback catches a throw from forEach; a second timer
// after it
setTimeout(() => { try { [1].forEach(() => { throw "in timer"; }); } catch (e) { console.log("timer caught", e); } }, 1);
setTimeout(() => { console.log("second timer", [3, 1, 2].sort().join(",")); }, 2);
