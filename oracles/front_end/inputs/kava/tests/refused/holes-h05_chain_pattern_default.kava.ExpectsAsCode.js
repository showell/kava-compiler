// refused: defaults: this default value is no literal, and a pattern's default is a literal (a number, a string, a boolean, `null` or `undefined`) or nothing: read the item, then test it: `const v = a === undefined ? d : a` (line 5, column 4)
const R                = { xs: [] };
function w() {
  let a;
  [a = R?.xs] = [];
  a.length = 9;
}
w();
print_line(`${R.xs.length}`);
