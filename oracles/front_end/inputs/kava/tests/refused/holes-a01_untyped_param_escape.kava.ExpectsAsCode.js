// refused: type: `xs` is i64[], and `u`'s parameters have no type, so untyped code could change it: type that parameter as `i64[]` (line 7, column 5)
function u(a) {
  a[3] = 1;
}
function g()      {
  const xs        = [];
  u(xs);
  return xs.length;
}
print_line(`${g()}`);
