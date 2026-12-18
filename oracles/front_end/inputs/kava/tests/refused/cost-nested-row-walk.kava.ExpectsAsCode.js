// refused: cost: the loop at line 5 walks `row.length`, and `row` is an item of the array its loop at line 4 walks, and no claim names an item's size, so kava can't trace it to a size the claim `grid.length` names: walk a parameter or a local by name (line 5, column 5)
function cells(grid         )                                  {
  let t      = 0;
  for (const row of grid) {
    for (const c of row) t += c;
  }
  return t;
}
               
                                                   
 
print_line(`${cells([[1, 2], [3]])}`);
