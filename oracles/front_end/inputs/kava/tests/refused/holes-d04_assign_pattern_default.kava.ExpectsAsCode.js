const XS        = [];
function u() {
  let a;
  [a = XS] = [];
  a.length = 9;
}
u();
print_line(`${XS.length}`);
