// An i32 and an i64 agree on no one item type (arrays don't widen), so the
// items written in the loop's head have none: the near miss of
// loop-head-array.kava.
function total(a: i32, b: i64): i64 {
  let t: i64 = 0;
  for (const k of [a, b]) t = t + k;
  return t;
}
print_line(`${total(1, 2)}`);
