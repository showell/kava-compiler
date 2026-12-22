// A default that is no literal is refused in every pattern: a near miss of
// loop-head-default.kava.
function firsts(grid: i64[][]): i64 {
  let t: i64 = 0;
  for (const [a = grid.length] of grid) t += a;
  return t;
}
print_line(`${firsts([[1]])}`);
