// A default on a pattern that binds no name, `[[] = f()]`, has no name to
// place its fault at: the fault stands at its function and says so.
// Its near miss, a literal default there, is shapes.kava's unnamed_default.
function heads(grid: i64[][]): i64                          {
  let t: i64 = 0;
  for (const [[] = grid.index_of(null)] of grid) t += 1;
  return t;
}

               
                                  
 
print_line(`${heads([[], []])}`);
