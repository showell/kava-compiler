const XS: i64[] = [];
function u(a = XS) {
  a[0] = "s";
}
function g(): i64 {
  u();
  return XS.length;
}
print_line(`${g()}`);
