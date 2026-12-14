// The audit's objdict shape: an object used as a dictionary, counts[key]
// read and written for __N__ distinct keys. Each read and write scans the
// properties, so the loop is quadratic: a known cliff until objects get a
// key index (the speed work). Reads scan once (Heap.found_property). The
// keys are made first, so the loop's linear work doesn't hide the cliff.
const keys = [];
for (let i = 0; i < __N__; i++) { keys.push("k" + i); }
const counts = {};
for (const k of keys) { counts[k] = (counts[k] || 0) + 1; }
let n = 0;
for (let pass = 0; pass < 2; pass++) { for (const k of keys) { n += counts[k]; } }
console.log(n);
