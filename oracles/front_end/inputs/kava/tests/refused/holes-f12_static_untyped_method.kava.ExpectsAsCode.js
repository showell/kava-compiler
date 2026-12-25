class Box {
             
  static put(a) {
    a.length = 9;
  }
}
const XS: i64[] = [];
Box.put(XS);
print_line(`${XS.length}`);
