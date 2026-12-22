function g()      {
  const xs        = [];
  xs[true] = 1;
  return xs.length;
}
print_line(`${g()}`);
