// refused: builtins: `String` isn't in kava: its builtins are listed in LANGUAGE.md, section 2.19 (line 3, column 1)
// A builtin's prototype is fixed, every program's strings' `slice` among it.
String.prototype.slice = function (a) {
  return a;
};
print_line(`${"ab".slice(1)}`);
