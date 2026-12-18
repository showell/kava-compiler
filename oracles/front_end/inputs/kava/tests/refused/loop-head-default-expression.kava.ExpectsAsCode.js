// refused: defaults: this default value is no literal, and a pattern's default is a literal (a number, a string, a boolean, `null` or `undefined`) or nothing: read the item, then test it: `const v = a === undefined ? d : a` (line 6, column 15)
// A default that is no literal is refused in every pattern: a near miss of
// loop-head-default.kava.
function firsts(grid         )      {
  let t      = 0;
  for (const [a = grid.length] of grid) t += a;
  return t;
}
print_line(`${firsts([[1]])}`);
