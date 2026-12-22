// refused: builtins: `Object` isn't in kava: its builtins are listed in LANGUAGE.md, section 2.19 (line 4, column 3)
function g()      {
  const xs        = [];
  Object.assign(xs, { 3: 1 });
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
