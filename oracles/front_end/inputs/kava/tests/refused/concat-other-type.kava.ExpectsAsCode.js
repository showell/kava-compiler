// Arrays don't widen, so an i32[] concatenated to an i64[] mixes two types:
// the near miss of concat.kava.
function joined(xs: i64[], ys: i32[]): i64[] {
  return xs.concat(ys);
}
print_line(`${joined([1], [2])}`);
