// refused: `row` is an item lent by `rows`, and a closure can't take a loan (line 4, column 42)
    const rows = [[1], [2]];
const later = [];
for (const row of rows) later.push(() => row.length);
print_line(`${later.length}`);
