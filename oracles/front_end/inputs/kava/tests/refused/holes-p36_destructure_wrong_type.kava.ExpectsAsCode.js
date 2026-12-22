function g()      {
  const xs        = [0];
  [xs[0]] = ["a"];
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
