// refused: `row` is an item lent by `rows`, which is lent, and `push` would change it: lend `rows` for change instead (`inout rows`) (line 5, column 27)
// An item of a lent parameter changed in a loop: the near miss of
// kava/tests/lent-shadowed.kava, whose nested function changes its own.
function f(     rows) {
  for (const row of rows) row.push(3);
  return rows.length;
}

    const table = [[1]];
print_line(`${f(     table)}`);
