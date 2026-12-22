function g()      {
  const xs        = [1];
  ++xs.length;
  const v      = xs[1];
  return v;
}
print_line(`${g()}`);
