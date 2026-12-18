// refused: type: this literal is spelled with a decimal point or an exponent, and an i32 takes an integer literal: write `2` (line 6, column 16)
// A typed place (argument) takes `2.0`, a whole number spelled as no integer.
function f(n     )      {
  return n;
}
print_line(`${f(2.0)}`);
