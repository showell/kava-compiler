// refused: cost: the loop at line 8 walks `r.length`, and `row` is an item of the array its loop at line 4 walks, and no claim names an item's size, so kava can't trace it to a size the claim `grid.length` names: walk a parameter or a local by name (line 8, column 5)
function main(grid         )                                  {
  let t      = 0;
  for (const row of grid) {
    const m                  = new Map();
    m.set(0, row);
    const r = m.get(0);
    for (const c of r) t++;
  }
  return t;
}
              
                                                   
 
print_line(`${main([[1, 2], [3]])}`);
