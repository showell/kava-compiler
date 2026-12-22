class U {
  constructor() {
    this.a = null;
  }
}
const XS        = [];
function u() {
  const w = new U();
  w.a = XS;
  w.a.length = 9;
}
u();
print_line(`${XS.length}`);
