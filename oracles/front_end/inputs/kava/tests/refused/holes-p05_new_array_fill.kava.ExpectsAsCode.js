// refused: type: `new Array(3).fill(0)` has no known type (it has no known type: `fill` isn't a builtin with a known answer), and `xs` is i64[]: annotate where `new Array(3).fill(0)` comes from as `i64[]` (line 3, column 21)
function g()      {
  const xs        = new Array(3).fill(0);
  const v      = xs[0];
  return v;
}
console.log(g());
