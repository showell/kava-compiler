// Adversarial pass 14: a default in a loop's head pattern runs on every
// trip, so `grid.indexOf(...)` there walks grid once an empty row.
function heads(grid: i64[][]): i64                          {
  let t: i64 = 0;
  for (const [a = grid.index_of([])] of grid) ++t;
  return t;
}

               
                                  
 
print_line(`${heads([[], []])}`);
