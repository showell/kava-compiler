// x86/roc/LoopInvariants.roc's plan: an outer `for (;;)`'s back jump lands on
// the inner loop's head, so the inner loop keeps nothing.
// As s7; checked mode traps at the product on the second outer pass.
function f(xs           , n     )      {
  let cells            = xs;
  let a      = 1;
  const b      = 1000;
  let count      = 0;
  let j      = 0;
  for (;;) {
    while (j < n) {
      if (cells[a * b - j]) count = count + 1;
      j++;
    }
    a = 1125899906842624;
    cells = xs;
    j = 0;
    count = count + 1000;
    if (count > 100000) break;
  }
  return count;
}
const cells            = [];
for (let i      = 0; i < 1001; i++) cells.push(true);
print_line(`${f(cells, 1)}`);
