// refused: defaults: `t`'s parameter `a` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call (line 3, column 20)
const XS        = [];
function t(k     , a = XS)      {
  a.length = 9;
  return k;
}
print_line(`${t(1)}`);
print_line(`${XS.length}`);
