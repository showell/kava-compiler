function g(): i64 {
  const xs: i64[] = [];
  const k: number = 1.5;
  xs[k] = 1;
  const v: i64 = xs.length;
  return v;
}
print_line(`${g()}`);
