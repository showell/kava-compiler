const XS        = [];
function u([a] = [XS]) {
  a[3] = 1;
}
u();
print_line(`${XS.length}`);
