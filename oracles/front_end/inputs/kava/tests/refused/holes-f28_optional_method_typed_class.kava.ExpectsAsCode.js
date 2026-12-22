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
