// refused: type: `Array.from({ ... })` has no known type (it has no known type: `from` isn't a builtin with a known answer), and `xs` is i64[]: make it filled, with its item type: `new Array<i64>(n).fill(v)` (line 3, column 21)
function g()      {
  const xs        = Array.from({ length: 3 });
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
