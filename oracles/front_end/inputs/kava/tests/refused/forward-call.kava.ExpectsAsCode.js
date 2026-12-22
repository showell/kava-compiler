// General policy: a top-level call runs its callee, and every function it calls, before a later top-level `const` is declared.
function report()       {
  print_line(`${total()}`);
}
function total()      {
  return base + 1;
}
report();
const base      = 2;
