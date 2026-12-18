function g()      {
  const xs        = [0];
  const k      = -1;
  xs[k] = 1;
  const v      = xs.length;
  return v;
}
print_line(`${g()}`);
