// A loop over a lent array, its items read in place, appended to an owned string, which `return` moves.
function joined(rows) {
  let out = "";
  for (const row of rows) {
    out += row.length;
  }
  return out;
}
const rows = [[1], [2, 3]];
console.log(`${joined(rows)}`);
