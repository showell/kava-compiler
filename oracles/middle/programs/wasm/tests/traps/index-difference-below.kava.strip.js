// trap: kava: item read outside the array: `[]`
// A difference read at once as an item, below 0, is past the length
// unsigned and traps with the read's message (wasm/roc/LowerTraps.roc,
// `index_sum_trap`), after the reads inside.
const xs = [1, 2, 3];
let total = 0;
for (let i = 3; i > -2; --i) {
  total = total + xs[i - 1];
  console.log(`${total}`);
}
