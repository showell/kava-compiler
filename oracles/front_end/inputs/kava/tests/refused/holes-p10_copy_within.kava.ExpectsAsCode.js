function g()      {
  const xs        = [1, 2];
  xs.copyWithin(1, 0);
  const v      = xs[1];
  return v;
}
print_line(`${g()}`);
