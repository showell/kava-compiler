// A typed rest parameter, `...xs: i64[]`, called with no rest arguments:
// the call builds xs itself, boxed, so x86/roc/LaidOut.roc never takes it
// for an `i64[]` laid out as words (the lowering types only a plain
// parameter, LoweringBasics' `typed_parameters_of`). The program's own
// `i64[]`, made by a literal, keeps its words.
function first(...xs       )      {
  xs.push(7);
  xs.push(-8);
  return xs[0] + xs[1];
}
function main()       {
  const items        = [4, 5];
  print_line(`${items[0]} ${items.length} ${first()}`);
}
main();
