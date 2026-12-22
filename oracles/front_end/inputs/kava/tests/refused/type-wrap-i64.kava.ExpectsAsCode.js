// The campfire port asked for explicit wrapping (canvas/campfire/FRICTION.md); an i64 can't wrap as 64 bits do (decided 2026-11-29).
function grow(x     )      {
  return to_i64_wrapped(x * 2);
}
print_line(`${grow(3)}`);
