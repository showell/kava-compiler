// The audit's objdict shape: an object used as a dictionary, counts[key]
// read and written for __N__ distinct keys. Each read and write finds its
// key through the object's key index (vm/heap.ml's Heap.Properties), so the
// loop is linear; a scan of the keys, as before the index, makes it
// quadratic. The keys are made first, so the loop's linear work doesn't
// hide a cliff.
const keys = [];
for (let i = 0; i < __N__; ++i) { keys.push("k" + i); }
const counts = {};
for (const k of keys) { counts[k] = (counts[k] || 0) + 1; }
let n = 0;
for (let pass = 0; pass < 2; ++pass) { for (const k of keys) { n += counts[k]; } }
console.log(n);
