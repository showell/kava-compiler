// The audit's objdict shape: an object used as a dictionary, counts[key]
// read and written for __N__ distinct keys. Each read and write scans the
// properties, so the loop is quadratic: a known cliff until objects get a
// key index (the speed work). Reads scan once (Heap.found_property).
const counts = {};
for (let i = 0; i < __N__; i++) { const k = "k" + i; counts[k] = (counts[k] || 0) + 1; }
let n = 0;
for (let i = 0; i < __N__; i++) { n += counts["k" + i]; }
console.log(n);
