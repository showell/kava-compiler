function g()      {
  const xs        = [7];
  ({ n: xs.length } = { n: 4 });
  return xs.length;
}
print_line(`${g()}`);
