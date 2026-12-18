// refused: builtins: this writes into `String.prototype`, and kava's builtins are fixed: name your own function instead (line 3, column 1)
// A builtin's prototype is fixed, every program's strings' `slice` among it.
String.prototype.slice = function (a) {
  return a;
};
print_line(`${"ab".slice(1)}`);
