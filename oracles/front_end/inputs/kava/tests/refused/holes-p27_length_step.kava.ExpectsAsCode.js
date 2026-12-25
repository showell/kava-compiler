function g(): i64 {
  const xs: i64[] = [1];
  ++xs.length;
  const v: i64 = xs[1];
  return v;
}
print_line(`${g()}`);
