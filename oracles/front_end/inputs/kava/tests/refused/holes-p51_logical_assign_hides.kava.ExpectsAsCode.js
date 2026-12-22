const XS        = [1];
function g() {
  let b = null;
  b ||= XS;
  b.length = 9;
  return XS.length;
}
print_line(`${g()}`);
