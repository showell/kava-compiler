class U {
  constructor(a) {
    this.a = a;
  }
}
const XS: i64[] = [];
function u() {
  const w = new U(XS);
  w.a[3] = 1;
}
u();
print_line(`${XS.length}`);
