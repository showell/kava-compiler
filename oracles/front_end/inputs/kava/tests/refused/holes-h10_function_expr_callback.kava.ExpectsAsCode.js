function g(): i64 {
  const xs: i64[] = [1];
  xs.for_each(function (v, i, arr) {
    arr.length = 9;
  });
  return xs.length;
}
print_line(`${g()}`);
