// A typed rest parameter, `...xs: boolean[]`, called with no rest
// arguments: the call builds xs itself, with boxed items, so
// x86/roc/LaidOut.roc never takes it for a `boolean[]` laid out as bytes
// (the lowering types only a plain parameter, LoweringBasics'
// `typed_parameters_of`, LaidOut's one home of them). The program's own
// `boolean[]`, made by a literal, keeps its bytes, and the rest array is
// pushed to, printed and read as a boxed array.
function first(...xs           )          {
  xs.push(false);
  xs.push(true);
  print_line(xs.join(","));
  return xs[1];
}
function main()       {
  const flags            = [true, false];
  print_line(`${flags[0]} ${flags.length} ${first()}`);
}
main();
