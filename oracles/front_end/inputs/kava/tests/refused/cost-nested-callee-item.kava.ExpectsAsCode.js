// refused: cost: `walk` at line 10 has no cost claim, and in `walk` at line 5 `row` is an item of the array its loop at line 4 walks, and no claim names an item's size, so the claim `grid.length` can't bound it (line 10, column 10)
function walk(g         )      {
  let t      = 0;
  for (const row of g) {
    for (const c of row) ++t;
  }
  return t;
}
function main(grid         )                                  {
  return walk(grid);
}
              
                                                   
 
print_line(`${main([[1, 2], [3]])}`);
