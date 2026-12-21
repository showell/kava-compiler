// One trap: a `%` by zero that a way reaches without the `divTrunc` before
// it traps with its own message: the `idiv` is shared only where no other
// way reaches the `%` (x86/roc/TypedLowering.roc, `shared_remainder`).
function rest(a     , b     , both         )      {
  if (both) {
    const q      = div_trunc(a, b);
  }
  const r      = a % b;
  return r;
}

print_line(`${rest(17, 5, true)} ${rest(17, 5, false)}`);
print_line(`${rest(7, 0, false)}`);
