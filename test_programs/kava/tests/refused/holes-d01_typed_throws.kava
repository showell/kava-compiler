const XS: i64[] = [];
function t(): void {
  throw XS;
}
function u() {
  try {
    t();
  } catch (e) {
    e.length = 9;
  }
}
u();
print_line(`${XS.length}`);
