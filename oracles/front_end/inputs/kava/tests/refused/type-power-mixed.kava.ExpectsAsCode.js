// refused: type: `b ** e` isn't an integer power: `**` takes two i32s or two i64s (an integer literal takes the other side's type); a power of numbers is `math_pow(x, y)` from kava/lib/math.kava, with no operator (line 5, column 15)
// `**` of an i32 and an i64: two of one type (integer-power.kava).
const b      = 2;
const e      = 3;
print_line(`${b ** e}`);
