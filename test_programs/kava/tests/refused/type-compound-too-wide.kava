// A compound write whose value is wider than its local is refused, and the
// fix converts the value it writes, `t = toI32(t + j)`, which passes.
function f(j: i64): i32 {
  let t: i32 = 0;
  t += j;
  return t;
}
print_line(`${f(3)}`);
