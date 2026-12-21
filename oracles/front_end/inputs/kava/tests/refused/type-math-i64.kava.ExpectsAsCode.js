// refused: type: `Math.sqrt(n)` has no known type (it is `Math.sqrt` on an i64, and an i64 becomes a number only by `to_number`, so the switch to floating-point arithmetic shows in the code), and `r` is number: convert it to its type where it comes from: `to_number(...)` of a number, or annotate its source as `number` (line 6, column 19)
// `Math` of an i64 that gives a number needs the i64 converted first, for
// the reason an i64 never widens (kava/LANGUAGE.md, 2.5; the campfire
// port's typed `Math`).
const n      = 16;
const r         = Math.sqrt(n);
print_line(`${r}`);
