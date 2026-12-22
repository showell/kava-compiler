// refused: builtins: `Array` isn't in kava: its builtins are listed in LANGUAGE.md, section 2.19 (line 4, column 1)
// A builtin's prototype takes no new property either: a helper is a
// function of your own.
Array.prototype.myHelper = function () {
  return 1;
};
print_line(`${[1].length}`);
