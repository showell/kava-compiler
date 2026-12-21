// refused: type: `a + b` adds i64 and number, and an i64 becomes a number only by `to_number`, so the switch to floating-point arithmetic shows in the code: convert one (`to_number(a)`) (line 6, column 15)
// An i32 beside an i64 or a number widens, exactly; an i64 beside a number
// doesn't (kava/LANGUAGE.md, 2.2; the campfire port's widenings).
const a      = 1;
const b         = 2.5;
print_line(`${a + b}`);
