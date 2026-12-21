// refused: defaults: this default value is no literal, and a pattern's default is a literal (a number, a string, a boolean, `null` or `undefined`) or nothing: read the item, then test it: `const v = a === undefined ? d : a` (line 16, column 15)
// Adversarial pass 14: a head's default calls a claimed linear function on
// grid, once a trip.
function total(g         )                            {
  let t      = 0;
  for (let i      = 0; i < g.length; ++i) t += 1;
  return t;
}

               
                                               
 

function heads(grid         )                               {
  let t      = 0;
  for (const [a = total(grid)] of grid) ++t;
  return t;
}

               
                                               
 
print_line(`${heads([[], []])}`);
