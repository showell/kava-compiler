function g(): i64 {
  const xs: i64[] = [1, 2];
  xs.reduce((s, v, i, arr) => {
    arr[9] = 1;
    return s;
  }, 0);
  return xs.length;
}
print_line(`${g()}`);
