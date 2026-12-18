// refused: type: `xs.length` is a place of a i64[], and a pattern can't hold what it writes to a type: make a new array: `xs.slice(0, n)` (line 4, column 9)
function g()      {
  const xs        = [7];
  ({ n: xs.length } = { n: 4 });
  return xs.length;
}
print_line(`${g()}`);
