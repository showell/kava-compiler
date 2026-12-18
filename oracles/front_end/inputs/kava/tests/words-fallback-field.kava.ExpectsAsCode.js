// An `i64[]` stored in a record's field, which x86/roc/LaidOut.roc's rule
// doesn't follow: js-x86 keeps the program's `i64[]`s boxed and prints what
// node prints.
                               
function main()       {
  const h         = { items: [5, 6] };
  h.items.push(7);
  print_line(`${h.items.length} ${h.items[2]}`);
}
main();
