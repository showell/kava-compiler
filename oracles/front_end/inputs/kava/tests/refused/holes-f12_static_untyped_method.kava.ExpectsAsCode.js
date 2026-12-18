// refused: type: `XS` is i64[], and `Box.put` is untyped code, so untyped code could change it: type that value as the type it holds, or keep `XS` from it (line 9, column 9)
class Box {
             
  static put(a) {
    a.length = 9;
  }
}
const XS        = [];
Box.put(XS);
print_line(`${XS.length}`);
