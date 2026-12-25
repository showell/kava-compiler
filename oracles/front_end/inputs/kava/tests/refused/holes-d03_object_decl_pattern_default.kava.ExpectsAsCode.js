const XS: i64[] = [];
function u() {
  const { a = XS } = {};
  a.length = 9;
}
u();
print_line(`${XS.length}`);
