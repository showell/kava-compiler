// refused: math: `Math` is read only as a member, `Math.<name>`, which are `floor`, `ceil`, `round`, `trunc`, `abs`, `sign`, `sqrt`, `min`, `max`, `random`, `fround`, `imul`, `PI`, `E`: `**` is the integer power, and a power of numbers is `math_pow` from kava/lib/math.kava (line 3, column 13)
// `Math?.pow`, an optional member.
console.log(Math?.pow(2, 0.5));
