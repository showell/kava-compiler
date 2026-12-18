// refused: type: `xs[3]` is a place of a i64[], and a pattern can't hold what it writes to a type: write it by `xs[3] = <a value>` (line 4, column 5)
function g()      {
  const xs        = [];
  [[xs[3]]] = [[1]];
  ({ a: { b: xs[5] } } = { a: { b: 1 } });
  return xs.length;
}
print_line(`${g()}`);
