// refused: type: `Infinity` is number, and `n` is i32: a number may hold a fraction or NaN, so name the rounding: `to_i32(math_floor(Infinity))` (line 8, column 16)
// `Infinity` and `NaN` are numbers, so a number's place takes them as
// they are, and an integer's place names the conversion.
function low(x        )         {
  return x;
}
print_line(`${low(Infinity)} ${low(NaN)}`);
const n      = Infinity;
print_line(`${n}`);
