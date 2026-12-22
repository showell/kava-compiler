// An i32 beside an i64 or a number widens, exactly; an i64 beside a number
// doesn't (kava/LANGUAGE.md, 2.2; the campfire port's widenings).
const a      = 1;
const b         = 2.5;
print_line(`${a + b}`);
