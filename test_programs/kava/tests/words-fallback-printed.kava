// An `i64[]` printed whole in a template, which x86/roc/LaidOut.roc's
// allow-list for words doesn't hold until slice W2: js-x86 keeps the
// program's `i64[]`s boxed (its `layout` remark: ReadOffList) and prints
// what node prints.
function main(): void {
  const few: i64[] = [1, -2, 3];
  few.push(4);
  print_line(`${few.join(",")} ${few.length} ${few[3]}`);
}
main();
