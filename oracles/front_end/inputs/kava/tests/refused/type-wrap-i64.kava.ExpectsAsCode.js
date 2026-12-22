// refused: type: `to_i64_wrapped` is refused: an i64 here holds at most ±(2^53 - 1), so 64-bit wrapping isn't defined for it: use `to_i32_wrapped`, or check the value's range explicitly (line 4, column 10)
// The campfire port asked for explicit wrapping (canvas/campfire/FRICTION.md); an i64 can't wrap as 64 bits do (decided 2026-11-29).
function grow(x     )      {
  return to_i64_wrapped(x * 2);
}
print_line(`${grow(3)}`);
