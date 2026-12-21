// refused: type: `t += j` writes `t + j` to `t`: `t + j` is i64, and `t` is i32: an i64 may be past an i32's range: write `to_i32(t + j)`, which traps when it is (line 6, column 3)
// A compound write whose value is wider than its local is refused, and the
// fix converts the value it writes, `t = toI32(t + j)`, which passes.
function f(j     )      {
  let t      = 0;
  t += j;
  return t;
}
print_line(`${f(3)}`);
