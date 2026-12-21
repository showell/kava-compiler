// One trap: `divTrunc` by zero ends the program before the `%` of the
// same slots that shares its `idiv` (x86/roc/TypedLowering.roc,
// `shared_remainder`): the trap is the quotient's, as checked mode's is.
function split(a     , b     )         {
  const q      = div_trunc(a, b);
  const r      = a % b;
  return q + " " + r;
}

print_line(split(-7, 2));
print_line(split(7, 0));
