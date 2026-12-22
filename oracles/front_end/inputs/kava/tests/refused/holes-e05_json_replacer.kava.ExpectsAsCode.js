// refused: builtins: `JSON` isn't in kava: its builtins are listed in LANGUAGE.md, section 2.19 (line 4, column 3)
function g()      {
  const xs        = [1, 2];
  JSON.stringify(xs, (k, v) => {
    if (k === "") v.length = 9;
    return v;
  });
  return xs.length;
}
print_line(`${g()}`);
