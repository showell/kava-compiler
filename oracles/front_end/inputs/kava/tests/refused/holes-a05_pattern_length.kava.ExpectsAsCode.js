function g()      {
  const xs        = [7];
  [xs.length] = [4];
  const v      = xs[3];
  return v + xs.length;
}
print_line(`${g()}`);
