// refused: type: `XS` is i64[], and `f` has no result type, so untyped code could change it: give it the result type `i64[]` (line 4, column 19)
const XS        = [];
function u() {
  const f = () => XS;
  f()[3] = 1;
}
u();
print_line(`${XS.length}`);
