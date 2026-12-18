// One function given two `i64[]` literals of two ranges: its parameter
// can't settle at one range, so the lowering's INTEGER ARRAYS rule refuses
// and the program is lowered again with the weaker rule, both arrays still
// words, their items of the whole i64 range (x86/ARRAY_LAYOUTS.md, §4a).
// js-x86 prints what node prints.
function total(items       )      {
  let sum      = 0;
  for (const x of items) sum = sum + x;
  return sum;
}
function main()       {
  const small        = [1, 2, 3];
  const large        = [1000000, -2000000];
  print_line(`${total(small)} ${total(large)}`);
}
main();
