// refused: math: `Math` isn't in kava, whose math builtins are `math_floor`, `math_ceil`, `math_round`, `math_trunc`, `math_abs`, `math_sign`, `math_sqrt`, `math_min`, `math_max`, `math_fround`, `math_imul`, `math_pi`, `math_e`: `**` is the integer power, and a power of numbers is `math_pow` from kava/lib/math.kava (line 3, column 11)
// `Math` read into an alias, whose members no rule would see.
const m = Math;
print_line(`${m.pow(2, 0.5)}`);
