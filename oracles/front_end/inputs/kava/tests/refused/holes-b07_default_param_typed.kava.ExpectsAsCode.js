const XS        = [];
function u(a = XS) {
  a[0] = "s";
}
function g()      {
  u();
  return XS.length;
}
print_line(`${g()}`);
