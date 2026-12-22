function g()      {
  const grid          = [[1]];
  grid?.for_each((row) => {
    row.length = 9;
  });
  return grid.length;
}
print_line(`${g()}`);
