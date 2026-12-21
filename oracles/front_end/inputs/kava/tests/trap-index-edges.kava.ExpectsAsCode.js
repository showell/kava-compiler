// An item read of a typed array in a loop, at each edge its trap tests:
// the first item, the last, an item pushed in the loop that reads it, and
// an index a call gives; then one at the length, which stops the program.
function edges(cells           , n     )      {
  let count      = 0;
  for (let i      = 0; i < n; ++i) {
    if (cells[0]) ++count;
    if (cells[cells.length - 1]) ++count;
    cells.push(true);
    if (cells[cells.length - 1]) ++count;
    if (cells[last(cells)]) ++count;
  }
  return count;
}
function last(cells           )      {
  return cells.length - 1;
}
function upto(cells           , n     )      {
  let count      = 0;
  for (let i      = 0; i <= n; ++i) {
    if (cells[i]) ++count;
  }
  return count;
}
print_line(`${edges([true, false, false], 3)}`);
print_line(`${upto([true, true, false], 2)}`);
print_line(`${upto([true, true, false], 3)}`);
