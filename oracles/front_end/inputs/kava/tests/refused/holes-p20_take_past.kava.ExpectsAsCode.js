function g(): i64 {
      const xs: i64[] = [];
  const v: i64 = xs.take(5);
  return v;
}
print_line(`${g()}`);
