// Walks: `for` with an index, `for ... of`, a walk that pushes as it
// goes (`for ... of` sees the items pushed), `break` and `continue`, and
// nested walks.
const a        = [5, 6, 7];
for (let i      = 0; i < a.length; i++) print_line(`${i} ${a[i]}`);
for (const x of a) print_line(`${x}`);
let n      = 0;
for (const x of a) {
  if (x < 20) a.push(x + 10);
  n = n + 1;
}
print_line(`${n} ${a.length}`);
let s      = 0;
for (const x of a) {
  if (x === 6) continue;
  if (x > 16) break;
  s = s + x;
}
print_line(`${s}`);
const e        = [];
for (const x of e) print_line(`never ${x}`);
let pairs      = 0;
const xs        = [1, 2, 3];
const ys        = [10, 20];
for (const x of xs) for (const y of ys) pairs = pairs + x * y;
print_line(`${pairs}`);
