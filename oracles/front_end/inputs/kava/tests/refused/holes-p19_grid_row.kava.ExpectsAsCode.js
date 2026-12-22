function g()      {
  const grid          = [[]];
  grid[0][3] = 1;
  const v      = grid[0][0];
  return v;
}
print_line(`${g()}`);
