function g(): i64 {
  const xs: i64[] = [];
  ({ a: xs[3] } = { a: 1 });
  const v: i64 = xs[0];
  return v;
}
print_line(`${g()}`);
