function keep(row) {
  return row.length;
}
own const rows = [[1], [2]];
print_line(`${rows.map(keep)}`);
