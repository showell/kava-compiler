// refused: type: `x ** 2` isn't an integer power: `**` takes two i32s or two i64s (an integer literal takes the other side's type); a power of numbers is `math_pow(x, y)` from kava/lib/math.kava, with no operator (line 4, column 15)
// `**` on numbers: a real power is a function of the program's own.
const x         = 1.5;
print_line(`${x ** 2}`);
