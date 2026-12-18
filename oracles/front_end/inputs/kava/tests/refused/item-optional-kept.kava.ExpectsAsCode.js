// refused: `xs[...]` is lent by `xs`, and this use would keep it: use it in place, or take it out (`xs.take(i)`) (line 3, column 11)
    const xs = [[1], [2]];
const a = xs?.[0];
print_line(`${a}`);
