// refused: defaults: this default value is no literal, and a pattern's default is a literal (a number, a string, a boolean, `null` or `undefined`) or nothing: read the item, then test it: `const v = a === undefined ? d : a` (line 6, column 15)
// Rows of records hold parts that can change, so the pattern is refused:
// a near miss of loop-head-default.kava.
function firsts(grid                )      {
  let t      = 0;
  for (const [r = { a: 0 }] of grid) t += r.a;
  return t;
}
print_line(`${firsts([[{ a: 1 }]])}`);
