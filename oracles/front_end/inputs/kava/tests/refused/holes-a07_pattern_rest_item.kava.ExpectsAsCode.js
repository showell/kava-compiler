function g()      {
  const grid          = [[1]];
  [...grid[3]] = [1];
  return grid.length;
}
print_line(`${g()}`);
