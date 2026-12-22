// Adversarial pass 14: a default in a loop's head pattern runs on every
// trip, so `grid.indexOf(...)` there walks grid once an empty row.
function heads(grid         )                               {
  let t      = 0;
  for (const [a = grid.index_of([])] of grid) ++t;
  return t;
}

               
                                  
 
print_line(`${heads([[], []])}`);
