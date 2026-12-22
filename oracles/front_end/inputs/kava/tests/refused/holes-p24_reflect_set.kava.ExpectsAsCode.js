function g()      {
  const xs        = [];
  Reflect.set(xs, 3, 1);
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
