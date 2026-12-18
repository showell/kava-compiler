function g()      {
  const xs        = [];
  const ys = xs;
  ys[3] = 1;
  return xs.length;
}
print_line(`${g()}`);
