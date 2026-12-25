function first(xs: i64[]): i64                     {
  if (xs.length === 0) return 0;
  const x0: i64 = xs[0];
  return x0;
}
print_line(`${first([5])}`);
