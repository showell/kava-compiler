function g()      {
  const xs        = [];
  [[xs[3]]] = [[1]];
  ({ a: { b: xs[5] } } = { a: { b: 1 } });
  return xs.length;
}
print_line(`${g()}`);
