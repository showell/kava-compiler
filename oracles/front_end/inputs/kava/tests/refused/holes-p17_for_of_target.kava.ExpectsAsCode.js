function g()      {
  const xs        = [];
  for (xs[3] of [1]) {}
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
