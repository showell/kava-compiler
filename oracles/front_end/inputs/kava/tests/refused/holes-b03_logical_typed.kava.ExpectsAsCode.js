function g()      {
  const xs        = [];
  const ys        = [];
  (xs || ys)[0] = "s";
  (xs ?? ys)[0] = "s";
  return xs.length;
}
print_line(`${g()}`);
