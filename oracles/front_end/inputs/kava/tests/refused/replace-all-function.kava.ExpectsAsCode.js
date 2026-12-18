// refused: type: `a function` is a built-in's text, a string, but it is a function: pass a string (line 5, column 27)
// A replacer function given to `replaceAll`: typed code takes two strings.
// The near miss is replace-all.kava.
const s         = "aXb";
print_line(`${s.replaceAll("X", () => "Y")}`);
