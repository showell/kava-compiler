// An i32's `Math.abs` traps at -2^31, as `-x` does, since no i32 holds
// 2^31 (kava/LANGUAGE.md, 2.4); an i64's range is symmetric, so its `abs`
// never traps. From the campfire port's typed `Math` (canvas/campfire/
// FRICTION.md). js-x86 refuses it until it compiles a trap on a call.
function size(x     )      {
  return Math.abs(x);
}

print_line(`${size(-5)}`);
print_line(`${size(-2147483648)}`);
