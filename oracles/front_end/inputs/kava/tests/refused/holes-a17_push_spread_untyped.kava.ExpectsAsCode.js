function g()      {
  const u = [];
  u[2] = 1;
  const xs        = [];
  xs.push(...u);
  const v      = xs[0];
  return v + xs.length;
}
print_line(`${g()}`);
