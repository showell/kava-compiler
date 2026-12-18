// `.length` counts UTF-16's units: ASCII, accents, a CJK text, an emoji
// (a surrogate pair) and the empty string, alone and added.
print_line(`${"hello".length} ${"".length}`);
print_line(`${"café".length} ${"naïve façade".length}`);
print_line(`${"日本語".length} ${"😀".length} ${("a😀b" + "é").length}`);
let s         = "";
if (!s) print_line("empty is falsy");
if (s + "x") print_line("x is truthy");
print_line(`${s.length + 1}`);
