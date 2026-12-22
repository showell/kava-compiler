function g()      {
  const xs        = [];
  ({ a: xs[3] } = { a: 1 });
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
