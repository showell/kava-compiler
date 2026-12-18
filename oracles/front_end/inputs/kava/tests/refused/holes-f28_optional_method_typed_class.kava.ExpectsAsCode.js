// refused: type: `XS` is i64[], and `Box.put`'s parameters have no type, so untyped code could change it: type that parameter as `i64[]` (line 11, column 10)
class Box {
             
  put(a) {
    a.length = 9;
  }
}
const XS        = [];
function g()      {
  const b      = new Box();
  b?.put(XS);
  return XS.length;
}
print_line(`${g()}`);
