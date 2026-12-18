const XS        = [];
function f() {
  XS[3] = 1;
}
function g()      {
  f();
  const v      = XS[0];
  return v;
}
print_line(`${g()}`);
