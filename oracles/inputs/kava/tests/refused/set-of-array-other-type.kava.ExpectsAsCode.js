// refused: type: `new Set(xs)` has no known type (it is an instance, whose types aren't proved yet), and `seen` is Set<i64>: annotate where `new Set(xs)` comes from as `Set<i64>` (line 5, column 26)
// An i32[] is no i64[] (arrays don't widen), so the Set made of it isn't a
// Set<i64>: the near miss of set-of-array.kava.
function distinct(xs       )      {
  const seen           = new Set(xs);
  return seen.size;
}
console.log(distinct([1, 2]));
