// refused: type: `2 ** 10` isn't an integer power: `**` takes two i32s or two i64s (an integer literal takes the other side's type); a power of numbers is `math_pow(x, y)` from kava/lib/math.kava, with no operator (line 4, column 17)
// Two integer literals that no typed place gives a type are no i32s
// (kava/LANGUAGE.md, 2.1).
print_line(`${2 ** 10}`);
