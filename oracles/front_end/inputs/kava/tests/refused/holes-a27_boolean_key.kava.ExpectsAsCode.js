function g(): i64 {
  const xs: i64[] = [];
  xs[true] = 1;
  return xs.length;
}
print_line(`${g()}`);
