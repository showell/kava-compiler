// An i32[] is no i64[] (arrays don't widen), so the Set made of it isn't a
// Set<i64>: the near miss of set-of-array.kava.
function distinct(xs: i32[]): i64 {
  const seen: Set<i64> = new Set(xs);
  return seen.size;
}
print_line(`${distinct([1, 2])}`);
