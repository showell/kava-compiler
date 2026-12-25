function g(): i64 {
  const xs: i64[] = [1, 2];
  xs.copyWithin(1, 0);
  const v: i64 = xs[1];
  return v;
}
print_line(`${g()}`);
