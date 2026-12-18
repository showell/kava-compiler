// refused: cost: `total(row)` at line 12 passes `row` for `vs`, and `row` is an item of the array its loop at line 12 walks, and no claim names an item's size, so kava can't trace it to a size the claim `grid.length` names: pass a parameter or a local by name (line 12, column 32)
function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                                              
 
function cells(grid         )                                  {
  let t      = 0;
  for (const row of grid) t += total(row);
  return t;
}
               
                                                   
 
print_line(`${cells([[1, 2], [3]])}`);
