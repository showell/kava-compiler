// refused: `row` is an item lent by `rows`, and this use would keep it: use it in place, or take it out of `rows` (`rows.take(...)`) (line 4, column 34)
    const rows = [[1], [2]];
const out = [];
for (const row of rows) out.push(row);
print_line(`${out}`);
