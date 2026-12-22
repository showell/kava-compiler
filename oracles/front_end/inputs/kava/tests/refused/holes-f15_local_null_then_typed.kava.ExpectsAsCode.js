const XS        = [];
function u() {
  let a = null;
  a = XS;
  a[0] = "s";
  a.length = 9;
}
u();
print_line(`${XS.length}`);
