// refused: fact left out: `grid[1]`: an item read of a i64[][] would share the item, which can change: pass it straight to a function's `lent` parameter (`f(lent grid[1])`), or loop with `for (const item of ...)`, where each item is lent in place (line 4, column 3)
function g()      {
  const grid          = [[1], [2]];
  grid[1][5] = 1;
  return grid[1].length;
}
print_line(`${g()}`);
