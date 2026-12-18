// A closure that captures an `i64[]` parameter reads it from its cell
// (LoadBoxed), a place x86/roc/LaidOut.roc's rule doesn't follow: js-x86
// keeps the program's `i64[]`s boxed (MadeElsewhere) and prints what node
// prints.
function f(a       )      {
  const g = ()      => a[1];
  return g();
}
function main()       {
  print_line(`${f([3, -4])}`);
}
main();
