function g(): i64 {
  const xs: i64[] = [1];
  const k: string = "length";
  xs[k] = 4;
  const v: i64 = xs[2];
  return v;
}
print_line(`${g()}`);
