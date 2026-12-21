// refused: type: `n` is i64, and `x` is number: an i64 becomes a number only by `to_number`, so the switch to floating-point arithmetic shows in the code: write `to_number(n)` (line 6, column 19)
// An i64 doesn't widen to a number, as an i32 does: the conversion could
// change it, so it is written (kava/LANGUAGE.md, 2.1; the rule the
// campfire port's widenings left standing).
const n      = 5;
const x         = n;
print_line(`${x}`);
