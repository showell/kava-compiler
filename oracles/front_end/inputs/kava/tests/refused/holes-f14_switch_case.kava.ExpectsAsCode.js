// refused: type: `XS` is i64[], and `u`'s parameters have no type, so untyped code could change it: type that parameter as `i64[]` (line 9, column 3)
const XS        = [];
function u(a) {
  switch (a) {
    case XS:
      a.length = 9;
  }
}
u(XS);
print_line(`${XS.length}`);
