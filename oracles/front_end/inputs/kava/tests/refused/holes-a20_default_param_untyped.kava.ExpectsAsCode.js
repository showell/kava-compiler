const XS        = [];
function u(a = XS) {
  a[3] = 1;
}
function g()      {
  u();
  return XS.length;
}
print_line(`${g()}`);
