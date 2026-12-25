function g(): i64 {
  const grid: i64[][] = [[1], [2]];
  grid[1][5] = 1;
  return grid[1].length;
}
print_line(`${g()}`);
