const XS        = [];
function u(a = XS) {
  a[3] = 1;
}
function w() {
  const loose = [];
  loose[5] = 1;
  u(loose);
}
w();
u();
print_line(`${XS.length}`);
