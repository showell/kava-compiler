function g(): i64 {
  const xs: i64[] = [];
  const ys: i64[] = [];
  (xs || ys)[0] = "s";
  (xs ?? ys)[0] = "s";
  return xs.length;
}
print_line(`${g()}`);
