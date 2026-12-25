function f(...xs: i64[]): i64 {
  return xs.length;
}
function u() {
  const a = [];
  a[2] = 1;
  return f(...a);
}
print_line(`${u()}`);
