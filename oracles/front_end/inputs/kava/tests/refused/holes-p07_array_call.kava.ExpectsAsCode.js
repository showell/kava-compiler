// refused: type: `Array(3)` has no known type (it has no known type: `Array` has no known answer), and `xs` is i64[]: annotate where `Array(3)` comes from as `i64[]` (line 3, column 21)
function g()      {
  const xs        = Array(3);
  const v      = xs[0];
  return v;
}
console.log(g());
