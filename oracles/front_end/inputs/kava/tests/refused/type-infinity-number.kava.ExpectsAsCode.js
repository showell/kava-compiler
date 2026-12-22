// `Infinity` and `NaN` are numbers, so a number's place takes them as
// they are, and an integer's place names the conversion.
function low(x        )         {
  return x;
}
print_line(`${low(Infinity)} ${low(NaN)}`);
const n      = Infinity;
print_line(`${n}`);
