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
