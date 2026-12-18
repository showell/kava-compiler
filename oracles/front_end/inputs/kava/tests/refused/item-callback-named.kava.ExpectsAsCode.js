// refused: `rows.map`'s callback must be written in place, so its use of each item can be held: write `rows.map((item) => ...)` (line 6, column 24)
function keep(row) {
  return row.length;
}
    const rows = [[1], [2]];
print_line(`${rows.map(keep)}`);
