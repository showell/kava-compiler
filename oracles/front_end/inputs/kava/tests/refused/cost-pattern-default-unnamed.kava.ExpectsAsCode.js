// refused: defaults: this default value is no literal, and a pattern's default is a literal (a number, a string, a boolean, `null` or `undefined`) or nothing: read the item, then test it: `const v = a === undefined ? d : a` (line 7, column 14)
// A default on a pattern that binds no name, `[[] = f()]`, has no name to
// place its fault at: the fault stands at its function and says so.
// Its near miss, a literal default there, is shapes.kava's unnamed_default.
function heads(grid         )                               {
  let t      = 0;
  for (const [[] = grid.index_of(null)] of grid) t += 1;
  return t;
}

               
                                               
 
print_line(`${heads([[], []])}`);
