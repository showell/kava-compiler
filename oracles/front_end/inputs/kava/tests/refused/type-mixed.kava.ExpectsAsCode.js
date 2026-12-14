// refused: type: `a + b` adds i64 and number, and an i64 can exceed 2^53, where a number may round it: convert one (`toNumber(a)`) (line 6, column 13)
// An i32 beside an i64 or a number widens, exactly; an i64 beside a number
// doesn't (kava/LANGUAGE.md, 2.2; the campfire port's widenings).
const a      = 1;
const b         = 2.5;
console.log(a + b);
