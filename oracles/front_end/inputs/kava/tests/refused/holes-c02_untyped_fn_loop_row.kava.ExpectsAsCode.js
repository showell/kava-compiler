const GRID          = [[1], [2]];
function u() {
  for (const row of GRID) {
    row[0] = "s";
  }
}
u();
print_line(`${GRID.length}`);
