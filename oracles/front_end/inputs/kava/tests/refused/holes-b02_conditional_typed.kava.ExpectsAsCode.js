function g(c: boolean): i64 {
  const xs: i64[] = [];
  const ys: i64[] = [];
  (c ? xs : ys)[0] = "s";
  return xs.length;
}
print_line(`${g(true)}`);
