// Arrays and plain objects: literals, index and property reads and writes,
// `.length`, `push` and `pop`, and shared references.
const xs = [];
for (let i = 0; i < 6; ++i) xs.push(i * 3);
console.log(`${xs} ${xs.length}`);
console.log(`${xs.pop()} ${xs.length} ${xs[0]} ${xs[4]} ${xs[99]} ${xs[-1]} ${xs[1.5]}`);
const ys = [1, 2];
ys.push(3);
console.log(`${ys.push(4)} ${ys}`);
ys[4] = 6;
ys[0] = "first";
console.log(`${ys} ${ys[0].length}`);
const empty = [];
console.log(`${empty.pop()} ${empty} ${[]}`);
const o = { a: 1, b: "x", c: true, d: null, e: undefined };
console.log(`${o.a} ${o.b} ${o.c} ${o.d} ${o.e}`);
o.a = o.a + 41;
o.f = [1, 2];
o["g h"] = "spaced";
console.log(`${o.a} ${o.f} ${o.missing} ${o["b"]} ${o["g h"]}`);
const shared = { n: 0 };
const pair = [shared, shared];
shared.n = 7;
console.log(`${pair[1].n} ${pair[0] === pair[1]} ${pair[0] === { n: 7 }}`);
console.log(`${[[1, [2, [3, [4]]]]]}`);
const words = ["apple", "pear", "fig"];
const counts = {};
for (let i = 0; i < words.length; ++i) {
  const w = words[i];
  if (counts[w] === undefined) counts[w] = 0;
  counts[w] = counts[w] + 1;
}
counts["pear"] = counts["pear"] + 10;
console.log(`${counts.apple} ${counts.pear} ${counts.fig} ${words.length} ${"abc"[1]} ${"abc"[5]}`);
let total = 0;
const grid = [[1, 2], [3, 4], [5, 6]];
for (let r = 0; r < grid.length; ++r) {
  for (let c = 0; c < grid[r].length; ++c) total = total + grid[r][c];
}
console.log(`${total} ${grid}`);
const big = [];
for (let i = 0; i < 6; ++i) big.push({ id: i, name: "item" + i });
console.log(`${big[5].id} ${big[5].name} ${big.length}`);
