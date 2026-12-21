// refused: not compiled yet: the method `pop` of an array (W6 lowers push, length and a string[]'s join; Array_methods slice of both ends, unshift and a boolean[]'s last_index_of of one value) (line 11, column 6)
// A proved loop's store, `a[x]` with `x < n`, has no test of its own in
// js-to-wasm (`loop_hoisting`, `store_guarded`: wasm/roc/LowerHoisting.roc, LowerTraps.roc), which
// holds because no array shrinks there: every array method but `push` is
// refused, `pop` among them, and kava refuses every `length` write. Were
// `pop` compiled, this store would run past the end (the array-span port is
// the proved store's near miss, held to node).
function shrink(a, n) {
  for (let x = 0; x < n; ++x) {
    a[x] = 0;
    a.pop();
  }
  return a.length;
}
const a = [1, 2, 3, 4];
console.log(`${shrink(a, 4)}`);
