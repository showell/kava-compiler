// refused: type: `XS` is i64[], and the array it goes in has no type, so untyped code could change it: write it with a type: `const written: <its type> = ...` (line 7, column 9)
const XS        = [];
function u(a) {
  a.length = 9;
}
function w() {
  u(...[XS]);
}
w();
print_line(`${XS.length}`);
