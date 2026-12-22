const XS        = [];
function u() {
  let f = null;
  outer: for (const v of [1]) {
    f = () => XS;
    break outer;
  }
  f().length = 9;
}
u();
print_line(`${XS.length}`);
