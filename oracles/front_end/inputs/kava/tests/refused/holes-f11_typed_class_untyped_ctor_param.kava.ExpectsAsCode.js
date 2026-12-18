// refused: type: `XS` is i64[], and `Box`'s parameters have no type, so untyped code could change it: type that parameter as `i64[]` (line 10, column 26)
class Box {
             
  constructor(a) {
    a.length = 9;
  }
}
const XS        = [];
function g()      {
  const b      = new Box(XS);
  return XS.length;
}
print_line(`${g()}`);
