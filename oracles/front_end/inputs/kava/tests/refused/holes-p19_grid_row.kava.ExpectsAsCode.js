// refused: fact left out: `grid[0]`: an item read of a i64[][] would share the item, which can change: pass it straight to a function's `lent` parameter (`f(lent grid[0])`), or loop with `for (const item of ...)`, where each item is lent in place (line 4, column 3)
function g()      {
  const grid          = [[]];
  grid[0][3] = 1;
  const v      = grid[0][0];
  return v;
}
print_line(`${g()}`);
