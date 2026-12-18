// refused: `row` is an item lent by `rows`, and this use would keep it: use it in place, or take it out of `rows` (`rows.take(...)`) (line 4, column 32)
    const rows = [[1], [2]];
const out = [];
rows.forEach((row) => out.push(row));
print_line(`${out}`);
