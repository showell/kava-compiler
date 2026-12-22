class Box {
             
  static put(a) {
    a.length = 9;
  }
}
const XS        = [];
Box.put(XS);
print_line(`${XS.length}`);
