// A spread in an array literal builds a new array: `[...xs]` a copy that
// changes without touching the original, `[...a, ...b]`, `[...xs, v]`,
// `[v, ...xs]`, an empty spread, a spread of a spread's result, and a
// copy of nested arrays, grown without growing the original (kava refuses
// an item read of one, which would share the row).
// kava holds a spread literal only in a typed place, so each is named.
const xs        = [1, 2, 3];
const copy        = [...xs];
copy.push(4);
copy[0] = 9;
console.log(xs.join(","), copy.join(","));
const a        = [1, 2];
const b        = [3];
const none        = [];
const both        = [...a, ...b];
const after        = [...a, 7];
const before        = [0, ...a];
console.log(both.join(","), after.join(","), before.join(","));
const empty        = [...none];
const padded        = [...none, ...a, ...none];
const again        = [...both, ...a];
const twice        = [...[...a, ...b], 4];
console.log(empty.length, padded.join(","), again.join(","), twice.join(","), both.length);
const rows          = [[1, 2], [3]];
const shallow          = [...rows];
shallow.push([5]);
console.log(rows.length, shallow.length);
const words           = ["b", "a"];
const sorted           = [...words];
sorted.sort((p, q) => (p < q ? -1 : p > q ? 1 : 0));
console.log(words.join(","), sorted.join(","));
