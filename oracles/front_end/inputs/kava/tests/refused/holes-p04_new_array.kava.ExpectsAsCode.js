// refused: type: `new Array(3)` has no known type (it has holes until it is filled), and `xs` is i64[]: make it filled, with its item type: `new Array<i64>(n).fill(v)` (line 3, column 21)
function g()      {
  const xs        = new Array(3);
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
