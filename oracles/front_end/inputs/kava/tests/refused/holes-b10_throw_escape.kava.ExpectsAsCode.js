// refused: type: `XS` is i64[], and a `throw` hands it to an untyped `catch`, so untyped code could change it: type that value as the type it holds, or keep `XS` from it (line 5, column 11)
const XS        = [];
function u() {
  try {
    throw XS;
  } catch (e) {
    e[3] = 1;
  }
}
u();
print_line(`${XS.length}`);
