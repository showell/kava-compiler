// refused: type: `x` is number, and `f`'s parameter `n` is i32: a number may hold a fraction or NaN, so name the rounding: `to_i32(math_floor(x))` (line 6, column 17)
function f(n     )      {
  return n;
}
const x         = 1.5;
print_line(`${f(x)}`);
