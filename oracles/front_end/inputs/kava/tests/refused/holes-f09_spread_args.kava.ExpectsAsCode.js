const XS        = [];
function u(a) {
  a.length = 9;
}
function w() {
  u(...[XS]);
}
w();
print_line(`${XS.length}`);
