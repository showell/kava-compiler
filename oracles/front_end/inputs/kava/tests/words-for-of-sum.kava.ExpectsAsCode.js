// An `i64[]` of whole-number literals walked by `for ... of`: js-x86 keeps
// its words, its items' range the lowering's INTEGER ARRAYS hull, 2 to 5
// (x86/ARRAY_LAYOUTS.md, §4a), and prints what node prints.
function main()       {
  const items        = [2, 3, 5];
  let sum      = 0;
  for (const x of items) sum = sum + x;
  print_line(`${sum} ${items.length}`);
}
main();
