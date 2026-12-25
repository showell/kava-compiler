const XS: i64[] = [];
function u() {
  try {
    throw XS;
  } catch (e) {
    e[3] = 1;
  }
}
u();
print_line(`${XS.length}`);
