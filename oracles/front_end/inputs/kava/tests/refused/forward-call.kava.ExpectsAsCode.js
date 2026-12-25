// General policy: a top-level call runs its callee, and every function it calls, before a later top-level `const` is declared.
function report(): void {
  print_line(`${total()}`);
}
function total(): i32 {
  return base + 1;
}
report();
const base: i32 = 2;
