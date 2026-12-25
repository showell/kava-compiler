function g(): i64 {
  const xs: i64[] = [];
  xs?.push("s");
  const v: i64 = xs[0];
  return v;
}
print_line(`${g()}`);
