// A default types an item in a loop's head alone; a declaration's item
// stays unknown: a near miss of loop-head-default.kava.
function first(xs: i64[]): i64 {
  const [a = 0] = xs;
  return a;
}
print_line(`${first([1])}`);
