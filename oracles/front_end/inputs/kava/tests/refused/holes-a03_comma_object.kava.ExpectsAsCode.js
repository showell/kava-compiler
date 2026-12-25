function g(): i64 {
  const xs: i64[] = [];
  (0, xs)[3] = 1;
  return xs.length;
}
print_line(`${g()}`);
