// An array written out in a loop's head, its items agreeing on one scalar
// type, gives each item that type: nothing else holds the array, so no
// untyped code can change it while the loop walks it. The near miss, an
// array of integer literals alone, is refused/type-loop-literal.kava; one
// whose items disagree is refused/loop-head-array-mixed.kava.
function total(xs       )      {
  let t      = 0;
  for (const k of [xs.length, 2]) {
    for (let i      = 0; i < k; i++) t += i;
  }
  for (const w of ["ab", "c"]) t += w.length;
  return t;
}

print_line(`${total([5, 6, 7])}`);
