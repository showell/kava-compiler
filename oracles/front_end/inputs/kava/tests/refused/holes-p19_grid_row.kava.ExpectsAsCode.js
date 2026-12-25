function g(): i64 {
  const grid: i64[][] = [[]];
  grid[0][3] = 1;
  const v: i64 = grid[0][0];
  return v;
}
print_line(`${g()}`);
