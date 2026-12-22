function g()      {
  const xs        = [];
  [xs[3] = 5] = [];
  return xs.length;
}
print_line(`${g()}`);
