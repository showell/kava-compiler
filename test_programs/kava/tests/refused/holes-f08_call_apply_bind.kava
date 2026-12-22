const XS: i64[] = [];
function u(a) {
  a.length = 9;
}
function w() {
  u.call(null, XS);
  u.apply(null, [XS]);
  u.bind(null, XS)();
}
w();
print_line(`${XS.length}`);
