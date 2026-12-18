// refused: defaults: `u`'s parameter `a` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call (line 3, column 12)
const XS        = [];
function u(a = XS) {
  a[0] = "s";
}
function g()      {
  u();
  return XS.length;
}
print_line(`${g()}`);
