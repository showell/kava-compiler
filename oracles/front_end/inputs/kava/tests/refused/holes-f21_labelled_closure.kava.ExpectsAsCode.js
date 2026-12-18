// refused: type: `XS` is i64[], and `f` has no result type, so untyped code could change it: give it the result type `i64[]` (line 6, column 15)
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
