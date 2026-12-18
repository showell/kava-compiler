// A closure that captures a `boolean[]` parameter reads it from its cell
// (LoadBoxed), a place x86/roc/LaidOut.roc's rule doesn't follow: js-x86
// keeps the program's `boolean[]`s boxed (its `layout` remark:
// MadeElsewhere) and prints what node prints.
function f(a           )          {
  const g = ()          => a[0];
  return g();
}
function main()       {
  print_line(`${f([true, false])}`);
}
main();
