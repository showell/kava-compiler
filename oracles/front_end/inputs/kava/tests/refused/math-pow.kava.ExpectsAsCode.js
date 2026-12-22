// refused: builtins: `Math` isn't in kava: its builtins are listed in LANGUAGE.md, section 2.19 (line 4, column 15)
// `Math.pow`, a power of numbers, isn't one of `Math`'s members here.
const x = 2;
print_line(`${Math.pow(x, 0.5)}`);
