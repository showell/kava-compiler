// Two `boolean[]`s compared by `===`, which x86/roc/LaidOut.roc's
// allow-list doesn't hold: js-x86 keeps the program's `boolean[]`s boxed
// (its `layout` remark: ReadOffList) and prints what node prints.
function grown(n     )            {
  const flags            = [true];
  for (let i      = 0; i < n; ++i) flags.push(i % 3 === 0);
  return flags;
}
function main()       {
  const a            = grown(3);
  const b            = grown(3);
  print_line(`${a === a} ${a === b} ${a.join(",") === b.join(",")} ${a.join(",")}`);
}
main();
