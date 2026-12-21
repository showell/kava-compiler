// x86/roc/LoopInvariants.roc's plan: an outer `for (;;)`'s back jump lands on
// the inner loop's head, so the inner loop keeps nothing.
// The pre-existing kept-array fact under a shared head: the outer swaps the array.
function f(xs           , ys           , n     )      {
  let cells            = xs;
  let count      = 0;
  let j      = 0;
  let k      = 0;
  for (;;) {
    while (j < n) {
      if (cells[j]) count = count + 1;
      ++j;
    }
    cells = ys;
    j = 0;
    ++k;
    if (k > 2) break;
  }
  return count;
}
print_line(`${f([true, true, true], [false, false, false], 3)}`);
