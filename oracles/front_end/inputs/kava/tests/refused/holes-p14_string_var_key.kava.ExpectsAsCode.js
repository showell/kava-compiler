function g()      {
  const xs        = [1];
  const k         = "length";
  xs[k] = 4;
  const v      = xs[2];
  return v;
}
print_line(`${g()}`);
