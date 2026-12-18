// A `boolean[]` stored in an object and read back by its field: the read is
// a place no maker made, which x86/roc/LaidOut.roc doesn't follow, so js-x86
// keeps the program's `boolean[]`s boxed (its `layout` remark:
// MadeElsewhere) and prints what node prints.
function grown(n     )            {
  const flags            = [true];
  for (let i      = 0; i < n; i++) flags.push(i % 3 === 0);
  return flags;
}
function main()       {
  const o                   = { f: grown(5) };
  o.f.push(false);
  o.f[0] = false;
  print_line(`${o.f.length} ${o.f[0]} ${o.f[3]} ${o.f.join("")} ${o.f.join(",")}`);
}
main();
