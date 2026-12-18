// refused: type: this literal is spelled with a decimal point or an exponent, and an i32 takes an integer literal: write `2` (line 3, column 7)
// A typed place (const) takes `2.0`, a whole number spelled as no integer.
const i      = 2.0;
print_line(`${i}`);
