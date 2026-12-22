// refused: builtins: `Math` isn't in kava: its builtins are listed in LANGUAGE.md, section 2.19 (line 3, column 15)
// `Math?.pow`, an optional member.
print_line(`${Math?.pow(2, 0.5)}`);
