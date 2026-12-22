// Rows of records hold parts that can change, so the pattern is refused:
// a near miss of loop-head-default.kava.
function firsts(grid                )      {
  let t      = 0;
  for (const [r = { a: 0 }] of grid) t += r.a;
  return t;
}
print_line(`${firsts([[{ a: 1 }]])}`);
