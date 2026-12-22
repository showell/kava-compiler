// refused: builtins: `Array` isn't in kava: its builtins are listed in LANGUAGE.md, section 2.19 (line 3, column 21)
function g()      {
  const xs        = Array.from({ length: 3 });
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
