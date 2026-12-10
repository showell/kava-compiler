// Walks: `for` with an index, `for ... of`, a walk that pushes as it
// goes (`for ... of` sees the items pushed), `break` and `continue`, and
// nested walks.
const a        = [5, 6, 7];
for (let i      = 0; i < a.length; i++) console.log(i, a[i]);
for (const x of a) console.log(x);
let n      = 0;
for (const x of a) {
  if (x < 20) a.push(x + 10);
  n = n + 1;
}
console.log(n, a.length);
let s      = 0;
for (const x of a) {
  if (x === 6) continue;
  if (x > 16) break;
  s = s + x;
}
console.log(s);
const e        = [];
for (const x of e) console.log("never", x);
let pairs      = 0;
const xs        = [1, 2, 3];
const ys        = [10, 20];
for (const x of xs) for (const y of ys) pairs = pairs + x * y;
console.log(pairs);
