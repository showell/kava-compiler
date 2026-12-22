var XS: i64[] = [];
function u() {
  globalThis.XS[3] = 1;
}
function g()      {
  u();
  return XS.length;
}
print_line(`${g()}`);
