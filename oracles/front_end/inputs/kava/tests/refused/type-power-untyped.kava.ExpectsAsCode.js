// refused: type: `xs[0] ** 2` isn't an integer power: `**` takes two i32s or two i64s (an integer literal takes the other side's type); a power of numbers is `math_pow(x, y)` from kava/lib/math.kava, with no operator (line 5, column 20)
// `**` of a value of no known type, in a typed program.
const k      = 1;
const xs = [2, 3];
print_line(`${k} ${xs[0] ** 2}`);
