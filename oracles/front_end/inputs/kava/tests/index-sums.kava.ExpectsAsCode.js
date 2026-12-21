// Item reads at an index summed just before, whose range test moves into
// the read's cold way (x86/roc/TypedLowering.roc, `index_sums_of`), at
// the edges that pass: the first item, the last (a sum one below the
// length), and a difference; and the shapes left as they were: a sum
// whose operand is added after the read's array, `j + a * b`.
function sums(cells           , n     )      {
  let count      = 0;
  for (let i      = 0; i < n; ++i) {
    for (let j      = 0; j < n; ++j) {
      if (cells[i + j]) ++count;
      if (cells[cells.length - 1 - j]) ++count;
    }
  }
  return count;
}
function swapped(cells           , x     , y     , n     )      {
  const a      = x % 1073741824;
  const b      = y % 1073741824;
  let count      = 0;
  for (let j      = 0; j < n; ++j) {
    if (cells[j + a * b]) ++count;
  }
  return count;
}
print_line(`${sums([true, false, true, true, false], 3)}`);
print_line(`${swapped([true, false, true, true, false, true], 2, 2, 2)}`);
