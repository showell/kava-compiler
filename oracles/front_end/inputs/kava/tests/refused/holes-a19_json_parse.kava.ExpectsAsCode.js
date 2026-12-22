// refused: builtins: `JSON` isn't in kava: its builtins are listed in LANGUAGE.md, section 2.19 (line 3, column 21)
function g()      {
  const xs        = JSON.parse("[1, null]");
  return xs.length;
}
print_line(`${g()}`);
