// refused: builtins: `Math` isn't in kava: its builtins are listed in LANGUAGE.md, section 2.19 (line 3, column 17)
// `Math` taken apart by a pattern.
const { pow } = Math;
print_line(`${pow(2, 0.5)}`);
