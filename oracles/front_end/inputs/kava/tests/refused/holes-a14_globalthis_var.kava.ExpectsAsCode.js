// refused: the program without its additions is not in the JavaScript subset: unsupported: `var` (use `let` or `const`) (line 2, column 1)
var XS: i64[] = [];
function u() {
  globalThis.XS[3] = 1;
}
function g()      {
  u();
  return XS.length;
}
print_line(`${g()}`);
