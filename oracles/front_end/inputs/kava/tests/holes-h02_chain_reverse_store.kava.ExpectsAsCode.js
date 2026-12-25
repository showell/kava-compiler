function g(): i64 {
  const xs: i64[] = [1];
  (xs?.reverse())[5] = 1;
  return xs.length;
}
print_line(`${g()}`);
