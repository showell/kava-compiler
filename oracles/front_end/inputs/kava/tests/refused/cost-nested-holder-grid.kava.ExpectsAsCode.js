// refused: cost: the loop at line 7 walks `r.length`, and `row` is an item of the array its loop at line 5 walks, and no claim names an item's size, so kava can't trace it to a size the claim `grid.length` names: walk a parameter or a local by name (line 7, column 5)
function main(grid         )                                  {
  let t      = 0;
  const g2          = [];
  for (const row of grid) g2.push(row);
  for (const r of g2) {
    for (const c of r) t++;
  }
  return t;
}
              
                                                   
 
print_line(`${main([[1, 2], [3]])}`);
