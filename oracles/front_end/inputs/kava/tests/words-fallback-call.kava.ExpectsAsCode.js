// A call of an arrow held in a variable, whose answer kava proves an
// `i64[]`: x86/roc/LaidOut.roc follows no function value but a direct
// call's, so it misses here, and js-x86 keeps the program's `i64[]`s boxed
// and prints what node prints.
function main()       {
  const g = ()        => [3, 5];
  const a        = g();
  a.push(8);
  const b        = [1, 2];
  print_line(`${a[0]} ${a[1]} ${a[2]} ${a.length} ${b[1]}`);
}
main();
