const XS        = [];
function t()       {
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
