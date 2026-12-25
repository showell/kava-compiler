const XS: i64[] = [];
class U {
  a = XS;
}
function u() {
  const w = new U();
  w.a.length = 9;
}
u();
print_line(`${XS.length}`);
