// An i64 doesn't widen to a number, as an i32 does: the conversion could
// change it, so it is written (kava/LANGUAGE.md, 2.1; the rule the
// campfire port's widenings left standing).
const n: i64 = 5;
const x: number = n;
print_line(`${x}`);
