// A `boolean[]`'s `pop`, which x86/roc/LaidOut.roc's allow-list doesn't
// hold: js-x86 keeps the program's `boolean[]`s boxed (its `layout` remark:
// ReadOffList) and prints what node prints, the pop of an empty array too.
function grown(n     )            {
  const flags            = [true];
  for (let i      = 0; i < n; i++) flags.push(i % 3 === 0);
  return flags;
}
function main()       {
  const a            = grown(4);
  print_untyped(a.pop(), a.pop(), a.length, a.join(","));
  const e            = [];
  print_untyped(e.pop(), e.length);
}
main();
function print_untyped(...values) {
  print_line(values.join(" "));
}
