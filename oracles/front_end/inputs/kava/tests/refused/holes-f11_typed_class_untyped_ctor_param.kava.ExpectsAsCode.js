class Box {
             
  constructor(a) {
    a.length = 9;
  }
}
const XS: i64[] = [];
function g(): i64 {
  const b: Box = new Box(XS);
  return XS.length;
}
print_line(`${g()}`);
