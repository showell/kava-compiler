// refused: type: `grid.for_each(a function)` hands the items of a i64[][] to untyped code, which could change them: loop with `for (const item of ...)`, where each item keeps its type (line 4, column 17)
function g()      {
  const grid          = [[1]];
  grid?.for_each((row) => {
    row.length = 9;
  });
  return grid.length;
}
print_line(`${g()}`);
