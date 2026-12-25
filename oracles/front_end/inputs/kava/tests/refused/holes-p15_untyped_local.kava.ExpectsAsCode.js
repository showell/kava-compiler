function g(): i64 {
  let ys = [0];
  ys[3] = 1;
  const v: i64 = ys[1];
  return v;
}
print_line(`${g()}`);
