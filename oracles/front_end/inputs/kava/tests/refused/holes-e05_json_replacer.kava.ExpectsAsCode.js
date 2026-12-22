// refused: builtins: `JSON` isn't in kava: serialization waits for a program that needs it, and a value's text is a template, `${x}` (line 4, column 3)
function g()      {
  const xs        = [1, 2];
  JSON.stringify(xs, (k, v) => {
    if (k === "") v.length = 9;
    return v;
  });
  return xs.length;
}
print_line(`${g()}`);
