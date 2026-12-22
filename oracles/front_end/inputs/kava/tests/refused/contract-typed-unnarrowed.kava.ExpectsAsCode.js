function first(xs       )                          {
  if (xs.length === 0) return 0;
  const x0      = xs[0];
  return x0;
}
print_line(`${first([5])}`);
