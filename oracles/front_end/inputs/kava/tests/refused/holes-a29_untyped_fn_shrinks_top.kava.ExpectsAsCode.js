const XS        = [1, 2, 3];
function u() {
  XS.length = 9;
  XS.splice(1, 0, 5);
}
u();
print_line(`${XS.length}`);
