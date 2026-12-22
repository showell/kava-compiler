const XS        = [];
function u() {
  const a = XS;
  a[3] = 1;
  a.length = 9;
}
u();
print_line(`${XS.length}`);
