// refused: defaults: a parameter of `u` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call (line 3, column 13)
const XS        = [];
function u([a] = [XS]) {
  a[3] = 1;
}
u();
print_line(`${XS.length}`);
