// refused: type: `Array(3)` has no known type (it has no known type: `Array` has no known answer), and `xs` is i64[]: make it filled, with its item type: `new Array<i64>(n).fill(v)` (line 3, column 21)
function g()      {
  const xs        = Array(3);
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
