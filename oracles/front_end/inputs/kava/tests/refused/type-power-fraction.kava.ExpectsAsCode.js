// refused: type: `b ** 0.5` isn't an integer power: `**` takes two i32s or two i64s (an integer literal takes the other side's type); a power of numbers is `math_pow(x, y)` from kava/lib/math.kava, with no operator (line 4, column 15)
// `**` of an i32 and a fraction.
const b      = 2;
print_line(`${b ** 0.5}`);
