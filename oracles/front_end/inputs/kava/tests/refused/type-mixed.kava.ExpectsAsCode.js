// An i32 beside an i64 or a number widens, exactly; an i64 beside a number
// doesn't (kava/LANGUAGE.md, 2.2; the campfire port's widenings).
const a: i64 = 1;
const b: number = 2.5;
print_line(`${a + b}`);
