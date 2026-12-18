// refused: defaults: this default value is no literal, and a pattern's default is a literal (a number, a string, a boolean, `null` or `undefined`) or nothing: read the item, then test it: `const v = a === undefined ? d : a` (line 6, column 2)
function q(x     )                      {
  return x % 4;
}
let a = 0;
[a = q(-7)] = [];
print_line(`${a}`);
