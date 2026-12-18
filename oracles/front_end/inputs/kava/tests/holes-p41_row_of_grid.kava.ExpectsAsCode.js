function g()      {
  const grid          = [[0]];
  for (const row of grid) row[3] = 1;
  let total      = 0;
  for (const row of grid) total = total + row.length;
  return total;
}
print_line(`${g()}`);
