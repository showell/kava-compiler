function g()      {
  const xs        = [1];
  const ys        = xs.with(0, 2);
  const v      = ys[0];
  return v;
}
print_line(`${g()}`);
