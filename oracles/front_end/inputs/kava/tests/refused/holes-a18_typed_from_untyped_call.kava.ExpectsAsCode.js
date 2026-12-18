// refused: type: `mk()` has no known type (it is a call of `mk`, which has no result type), and `xs` is i64[]: give `mk` the result type `i64[]`, declared by name: `function mk(...): i64[]` (line 8, column 21)
function mk() {
  const a = [];
  a[3] = 1;
  return a;
}
function g()      {
  const xs        = mk();
  return xs.length;
}
print_line(`${g()}`);
