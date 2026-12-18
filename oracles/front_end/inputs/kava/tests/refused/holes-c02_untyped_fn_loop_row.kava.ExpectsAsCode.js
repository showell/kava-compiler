// refused: type: `"s"` is string, and the i64[]'s item is i64: type the i64[]'s item as `string` (line 5, column 5)
const GRID          = [[1], [2]];
function u() {
  for (const row of GRID) {
    row[0] = "s";
  }
}
u();
print_line(`${GRID.length}`);
