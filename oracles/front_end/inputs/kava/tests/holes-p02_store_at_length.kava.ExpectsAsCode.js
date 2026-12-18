function g()      {
  const xs        = [];
  xs[0] = 1;
  xs[1] = 2;
  xs[xs.length] = 3;
  xs[0] = 5;
  const v      = xs[0] + xs[1] + xs[2];
  return v;
}
print_line(`${g()}`);
