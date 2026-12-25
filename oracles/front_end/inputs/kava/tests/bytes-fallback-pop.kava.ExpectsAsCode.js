// A `boolean[]`'s `pop`, which x86/roc/LaidOut.roc's allow-list doesn't
// hold: js-x86 keeps the program's `boolean[]`s boxed (its `layout` remark:
// ReadOffList) and prints what node prints, the pop of an empty array too.
function grown(n: i64): boolean[] {
  const flags: boolean[] = [true];
  for (let i: i64 = 0; i < n; ++i) flags.push(i % 3 === 0);
  return flags;
}
function main(): void {
  const a: boolean[] = grown(4);
  print_untyped(a.pop(), a.pop(), a.length, a.join(","));
  const e: boolean[] = [];
  print_untyped(e.pop(), e.length);
}
main();
function print_untyped(...values) {
  print_line(values.join(" "));
}
