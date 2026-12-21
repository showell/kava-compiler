// A `boolean[]` walked by `for ... of`, which x86/roc/LaidOut.roc's
// allow-list holds since slice W1b (x86/ARRAY_LAYOUTS.md): js-x86 keeps its
// bytes, the walk's step reads each by the layout's lowering, and it prints
// what node prints.
function grown(n     )            {
  const flags            = [true];
  for (let i      = 0; i < n; ++i) flags.push(i % 3 === 0);
  return flags;
}
function main()       {
  const a            = grown(10);
  let count      = 0;
  for (const f of a) {
    if (f) ++count;
  }
  print_line(`${a.length} ${count} ${a[0]} ${a[1]} ${a.join(",")}`);
}
main();
