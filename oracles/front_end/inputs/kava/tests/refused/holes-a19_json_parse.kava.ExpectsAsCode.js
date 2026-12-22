// refused: builtins: `JSON` isn't in kava: serialization waits for a program that needs it, and a value's text is a template, `${x}` (line 3, column 21)
function g()      {
  const xs        = JSON.parse("[1, null]");
  return xs.length;
}
print_line(`${g()}`);
