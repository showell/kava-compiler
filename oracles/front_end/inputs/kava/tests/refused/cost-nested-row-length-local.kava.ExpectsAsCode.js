// refused: cost: the loop at line 6 walks `w`, and `row` is an item of the array its loop at line 4 walks, and no claim names an item's size, so kava can't trace it to a size the claim `grid.length` names: walk a parameter or a local by name (line 6, column 3)
function widest(grid         )                               {
  let w      = 0;
  for (const row of grid) w = row.length;
  let t      = 0;
  for (let i      = 0; i < w; ++i) ++t;
  return t;
}
                
                                                   
 
print_line(`${widest([[1, 2], [3]])}`);
