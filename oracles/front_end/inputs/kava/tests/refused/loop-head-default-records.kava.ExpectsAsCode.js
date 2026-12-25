// Rows of records hold parts that can change, so the pattern is refused:
// a near miss of loop-head-default.kava.
function firsts(grid: { a: i64 }[][]): i64 {
  let t: i64 = 0;
  for (const [r = { a: 0 }] of grid) t += r.a;
  return t;
}
print_line(`${firsts([[{ a: 1 }]])}`);
