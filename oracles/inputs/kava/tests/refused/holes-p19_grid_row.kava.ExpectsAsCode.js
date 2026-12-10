// refused: type: `grid[0]`: an item read of a i64[][] would share the item, which can change: loop with `for (const item of ...)`, where each item is lent in place (line 4, column 3)
function g()      {
  const grid          = [[]];
  grid[0][3] = 1;
  const v      = grid[0][0];
  return v;
}
console.log(g());
