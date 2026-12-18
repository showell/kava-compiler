// refused: type: `a` has no known type (it is an array written with no type), and `first`'s parameter `xs` is i64[]: annotate where `a` comes from as `i64[]` (line 10, column 16)
function first(xs       )      {
  if (xs.length === 0) return 0;
  const v      = xs[0] + 1;
  return v;
}
function untyped() {
  const a = [];
  a[3] = 1;
  return first(a);
}
print_line(`${untyped()}`);
