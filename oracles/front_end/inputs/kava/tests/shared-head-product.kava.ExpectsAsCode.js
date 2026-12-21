// x86/roc/LoopInvariants.roc's plan: an outer `for (;;)`'s back jump lands on
// the inner loop's head, so the inner loop keeps nothing.
// for (;;) around a while sharing its head; the outer writes both a and the
// array's slot, so only the inner loop is planned.
function f(xs           , n     )      {
  let cells            = xs;
  let a      = 0;
  const b      = 2;
  let count      = 0;
  let j      = 0;
  for (;;) {
    while (j < n) {
      if (cells[a * b + j]) count = count + 1 + a * 10;
      ++j;
    }
    a = a + 1;
    cells = xs;
    j = 0;
    if (a > 3) break;
  }
  return count;
}
print_line(`${f([true, false, true, true, false, true, true, true, true, false, true, true, true], 2)}`);
