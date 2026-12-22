function g()      {
  const xs        = [1, 2];
  [xs[0], xs[1]] = [xs[1], xs[0]];
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
