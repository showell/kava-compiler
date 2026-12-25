function g(): i64 {
  const xs: i64[] = [];
  [xs[3] = 5] = [];
  return xs.length;
}
print_line(`${g()}`);
