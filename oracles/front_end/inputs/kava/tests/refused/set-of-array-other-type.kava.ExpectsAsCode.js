// refused: type: `xs` is the source of a Set<i64>, and its items are i32, not i64: write them in place, `new Set([item, ...])`, or make it empty, `new Set()`, and add each with `add(item)` (line 5, column 34)
// An i32[] is no i64[] (arrays don't widen), so the Set made of it isn't a
// Set<i64>: the near miss of set-of-array.kava.
function distinct(xs       )      {
  const seen           = new Set(xs);
  return seen.size;
}
print_line(`${distinct([1, 2])}`);
