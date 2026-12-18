// refused: type: `xs[0]` is a place of a i64[], and a pattern can't hold what it writes to a type: write it by `xs[0] = <a value>` (line 4, column 4)
function g()      {
  const xs        = [1, 2];
  [xs[0], xs[1]] = [xs[1], xs[0]];
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
