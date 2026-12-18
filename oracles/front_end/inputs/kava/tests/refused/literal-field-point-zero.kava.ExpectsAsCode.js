// refused: type: `2.0` is spelled with a decimal point or an exponent, and an i32 takes an integer literal: write `2` (line 4, column 3)
// A typed place (field) takes `2.0`, a whole number spelled as no integer.
class C {
               
}
print_line(`${new C().n}`);
