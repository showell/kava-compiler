function g(): i64 {
  const xs: i64[] = [];
  let ys: i64[] = [];
  (ys = xs)[0] = "s";
  return xs.length;
}
print_line(`${g()}`);
