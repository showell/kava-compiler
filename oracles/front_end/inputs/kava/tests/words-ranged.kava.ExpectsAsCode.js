// An `i64[]` of whole-number literals laid out as words with its items'
// range (x86/ARRAY_LAYOUTS.md, §4a: the lowering's INTEGER ARRAYS rule,
// `Integers` laid as words): walked by `for ... of` and read at an index,
// each item an `Integer` within 1 to 1024, so `divTrunc` by one and a `%`
// by 4 narrow (nibble's `places`). js-x86 prints what node prints.
function quarters(places       , program     )      {
  let run      = 0;
  for (const place of places) run = run * 4 + div_trunc(program, place) % 4;
  return run;
}
function main()       {
  const places        = [1024, 256, 64, 16, 4, 1];
  let total      = 0;
  for (let p      = 0; p < 4096; p = p + 7) total = total + quarters(places, p);
  print_line(`${total} ${places[0]} ${places[5]} ${places.length}`);
}
main();
