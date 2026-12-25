function mk() {
  const a = [];
  a[3] = 1;
  return a;
}
function g(): i64 {
  const xs: i64[] = mk();
  return xs.length;
}
print_line(`${g()}`);
