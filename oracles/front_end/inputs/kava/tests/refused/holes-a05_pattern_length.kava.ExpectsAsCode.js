// refused: type: `xs.length` is a place of a i64[], and a pattern can't hold what it writes to a type: make a new array: `xs.slice(0, n)` (line 4, column 4)
function g()      {
  const xs        = [7];
  [xs.length] = [4];
  const v      = xs[3];
  return v + xs.length;
}
print_line(`${g()}`);
