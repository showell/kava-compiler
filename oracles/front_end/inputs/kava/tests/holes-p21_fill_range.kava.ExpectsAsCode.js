function g()      {
  const xs        = [0];
  xs.fill(1);
  const v      = xs[0] + xs.length;
  return v;
}
print_line(`${g()}`);
