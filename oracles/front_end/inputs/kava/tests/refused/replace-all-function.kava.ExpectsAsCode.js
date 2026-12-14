// refused: type: `a function` is a built-in's text, a string, but it is a function: pass a string (line 5, column 25)
// A replacer function given to `replaceAll`: typed code takes two strings.
// The near miss is replace-all.kava.
const s         = "aXb";
console.log(s.replaceAll("X", () => "Y"));
