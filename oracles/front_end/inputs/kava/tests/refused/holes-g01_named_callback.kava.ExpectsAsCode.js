function u(v, i, arr) {
  arr.length = 9;
}
function g(): i64 {
  const xs: i64[] = [1];
  xs.for_each(u);
  return xs.length;
}
print_line(`${g()}`);
