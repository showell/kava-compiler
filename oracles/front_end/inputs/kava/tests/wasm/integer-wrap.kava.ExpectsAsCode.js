// ToInt32 by `| 0` and a floored division of integers, at their edges:
// fractions either way round, -0, NaN, the infinities, 2^31, 2^32 and past
// them, and quotients of every sign pair, whole and not.
//
// Typed, `x | 0` is kava's `wrapI32(x)`, and `math_floor(a / b)` of two
// i32s is `divFloor(a, b)`. An item read of an array of arrays is refused,
// so the pairs are two arrays walked side by side by one counter.
const xs           = [0, -0, 0.5, -0.5, 1.9, -1.9, 2147483647, 2147483648, -2147483648, -2147483649, 4294967296, 4294967297, 1e10, -1e10, 9007199254740991, NaN, Infinity, -Infinity];
let line         = "";
for (const x of xs) line = line + " " + to_i32_wrapped(x);
print_line(line);
const tops        = [7, -7, 7, -7, 6, -6, 0, -1, 2147483647, -2147483648];
const bottoms        = [2, 2, -2, -2, 3, 3, 5, 3, 2, 7];
let quotients         = "";
let k      = 0;
for (const a of tops) {
  let j      = 0;
  for (const b of bottoms) {
    if (j === k) quotients = quotients + " " + div_floor(a, b);
    ++j;
  }
  ++k;
}
print_line(quotients);
let h      = 0;
for (let i      = 0; i < 1000; ++i) h = to_i32_wrapped(to_number(h) * 31 + to_number(i));
print_line(`${h}`);
