// refused: cost: the rest `...` at line 4 copies each item of `grid`, and no claim names an item's size, so kava can't trace it to a size the claim `grid.length` names: walk the items' own elements by index (line 4, column 15)
function main(grid         )                               {
  let t      = 0;
  for (const [...rest] of grid) ++t;
  return t;
}
              
                                                   
 
print_line(`${main([[1, 2], [3]])}`);
