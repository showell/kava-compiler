function g(): i64 {
  const xs: i64[] = [1, 2];
  const ys: i64[] = xs.filter((v, i, arr) => {
    arr.length = 9;
    return true;
  });
  return xs.length + ys.length;
}
print_line(`${g()}`);
