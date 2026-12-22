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
