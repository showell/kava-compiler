// An `i64[]` of whole-number literals whose push leaves their range (a
// store past the hull): the lowering's INTEGER ARRAYS rule refuses it, and
// the program is lowered again with the weaker rule, the array still words
// but its items of the whole i64 range (x86/ARRAY_LAYOUTS.md, §4a). js-x86
// prints what node prints.
function main()       {
  const items        = [1, 2, 3];
  items.push(9007199254740991);
  let sum      = 0;
  for (const x of items) sum = sum + div_trunc(x, 2);
  print_line(`${sum} ${items.length} ${items[3]}`);
}
main();
