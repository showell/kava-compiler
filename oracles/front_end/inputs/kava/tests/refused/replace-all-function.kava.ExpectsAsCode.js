// refused: type: `a function` is a built-in's text, a string, but it is a function: pass a string (line 6, column 30)
// A replacer function given to `replaceAll`: typed code takes two strings.
// The near miss is replace-all.kava.
const s         = "aXb";
function main()       {
  print_line(`${s.replace_all("X", () => "Y")}`);
}
main();
