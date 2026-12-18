// A top-level `boolean[]` a function captures: the function reads a cell,
// a place no maker made, which x86/roc/LaidOut.roc doesn't follow, so js-x86
// keeps the program's `boolean[]`s boxed (its `layout` remark:
// MadeElsewhere) and prints what node prints.
const t: boolean[] = [true, false, true];
function flip(i: i64): boolean {
  t[i] = !t[i];
  return t[i];
}
function main(): void {
  print_line(`${flip(0)} ${flip(1)} ${t.length} ${t.join(",")}`);
  t.push(true);
  print_line(`${t[3]} ${t.length} ${t.join("/")}`);
}
main();
