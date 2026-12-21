// `a[i]++`, `a[i]--`, `++a[i]` and `--a[i]`, each a statement of its own:
// the item stepped, on an array's items, whole and fractional, an object's
// property by a computed key, a value whose kind isn't known, and a receiver
// that is `undefined`.
const a = [1, 2.5, 10];
const old0 = a[0];
++a[0];
const once0 = a[0];
++a[0];
const old2 = a[2];
--a[2];
const once2 = a[2];
--a[2];
console.log(`${old0} ${once0} ${a[0]} ${a[0]} ${old2} ${once2} ${a[2]} ${a[2]}`);
const old1 = a[1];
++a[1];
const once1 = a[1];
--a[1];
console.log(`${old1 === 2.5} ${once1 === 3.5} ${a[1] === 2.5} ${a[1] === 2.5}`);
++a[1];
++a[1];
--a[1];
console.log(`${a[1] === 3.5} ${a.length}`);

const counts = [0, 0, 0];
for (let i = 0; i < 10; ++i) ++counts[i % 3];
console.log(`${counts}`);
let i = 0;
--counts[i];
++i;
const shown = `${counts}`;
const first = counts[i];
++counts[i];
const second = counts[i];
++counts[i];
console.log(`${i} ${shown} ${first + second} ${counts}`);

const tally = {};
for (const word of ["red", "blue", "red", "green", "red"]) {
  if (tally[word] === undefined) tally[word] = 0;
  ++tally[word];
}
const key = "blue";
const shownTally = `${tally}`;
const oldBlue = tally[key];
--tally[key];
const blue = tally[key];
++tally["green"];
const green = tally["green"];
--tally[key];
console.log(`${shownTally} ${oldBlue} ${blue} ${green} ${tally[key]}`);

const byNumber = { 1: 5 };
++byNumber[1];
const six = byNumber[1];
++byNumber[1];
console.log(`${six} ${byNumber[1]} ${byNumber}`);

const halves = { h: 0.5 };
const h = "h";
++halves[h];
const half = halves[h];
++halves[h];
console.log(`${half === 1.5} ${-half === -1.5} ${halves.h === 2.5}`);

const rows = new Map();
rows.set("x", [0, 0]);
rows.set("y", { n: 7 });
const row = rows.get("x");
++row[1];
++row[1];
const other = rows.get("y");
--other["n"];
const shownRow = `${row}`;
const oldX = rows.get("x")[0];
++rows.get("x")[0];
console.log(`${shownRow} ${other} ${oldX} ${rows.get("x")}`);

let missing;
try {
  ++missing[0];
} catch (e) {
  console.log(`${e.message}`);
}
