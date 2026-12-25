// The item stays unknown, an item named with no default is `undefined` past the row's end: a near miss of
// loop-head-default.kava.
function firsts(grid: i64[][]): i64 {
  let t: i64 = 0;
  for (const [a] of grid) t += a;
  return t;
}
print_line(`${firsts([[1]])}`);
