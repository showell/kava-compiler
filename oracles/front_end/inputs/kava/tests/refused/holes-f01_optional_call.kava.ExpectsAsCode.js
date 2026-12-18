// refused: type: `XS` is i64[], and `u`'s parameters have no type, so untyped code could change it: type that parameter as `i64[]` (line 7, column 7)
const XS        = [];
function u(a) {
  a.length = 9;
}
function w() {
  u?.(XS);
}
w();
print_line(`${XS.length}`);
