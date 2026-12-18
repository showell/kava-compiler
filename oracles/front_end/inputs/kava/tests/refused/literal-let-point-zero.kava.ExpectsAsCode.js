// refused: type: this literal is spelled with a decimal point or an exponent, and an i64 takes an integer literal: write `2` (line 3, column 5)
// A typed place (let) takes `2.0`, a whole number spelled as no integer.
let i      = 2.0;
i = i + 1;
print_line(`${i}`);
