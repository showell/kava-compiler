// refused: `report` reads `base`, which is declared at line 10; JavaScript throws if it's read before then: move the declaration above this call (line 9, column 1)
// General policy: a top-level call runs its callee, and every function it calls, before a later top-level `const` is declared.
function report()       {
  print_line(`${total()}`);
}
function total()      {
  return base + 1;
}
report();
const base      = 2;
