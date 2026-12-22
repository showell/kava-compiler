function g()      {
  const xs        = [1];
  xs.splice(5, 0, 7);
  const v      = xs[1];
  return v;
}
print_line(`${g()}`);
