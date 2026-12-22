// refused: builtins: `Object` isn't in kava: its builtins are listed in LANGUAGE.md, section 2.19 (line 4, column 3)
function g()      {
  const xs        = [];
  Object.defineProperty(xs, "length", { value: 4 });
  return xs.length;
}
print_line(`${g()}`);
