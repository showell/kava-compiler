// refused: defaults: this default value is no literal, and a pattern's default is a literal (a number, a string, a boolean, `null` or `undefined`) or nothing: read the item, then test it: `const v = a === undefined ? d : a` (line 6, column 15)
// Adversarial pass 14: a default in a loop's head pattern runs on every
// trip, so `grid.indexOf(...)` there walks grid once an empty row.
function heads(grid         )                               {
  let t      = 0;
  for (const [a = grid.index_of([])] of grid) ++t;
  return t;
}

               
                                               
 
print_line(`${heads([[], []])}`);
