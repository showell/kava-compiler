// The item stays unknown, a default of another type than the row's items: a near miss of
// loop-head-default.kava.
function firsts(grid: i64[][]): i64 {
  let t: i64 = 0;
  for (const [a = "0"] of grid) t += a;
  return t;
}
print_line(`${firsts([[1]])}`);
