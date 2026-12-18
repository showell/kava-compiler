// refused: the program without its additions is not in the JavaScript subset: `**` takes a whole number spelled as an integer: write `2`, with no decimal point or exponent (line 5, column 20)
// `k ** 2.0`: `2.0` is written as a fraction, so it is no integer literal,
// whatever its value; the near miss is `k ** 2` (integer-power.kava).
const k      = 3;
print_line(`${k ** 2.0}`);
