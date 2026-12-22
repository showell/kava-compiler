// `math_floor(a / b)` of Integers, which wasm lowers to `i64.div_s` where
// js-x86's facts fuse the `/` and the call (a divisor at least 1), rounded
// down for a dividend below 0; and the pairs the facts leave to doubles, a
// divisor that may be 0 or negative, whose floor is Infinity, NaN or -0 as
// JavaScript's; and `%` of Integers, whose -0 the facts keep a double's,
// held to node. A literal `-9` is a negation, a double, so a negative
// Integer here is a difference (`i - 20`).
//
// Typed, an integer's `/` is refused and kava has no floor division (only
// `divTrunc`, rounded toward 0), so each floor is a number's. A typed
// integer holds no -0 (kava/LANGUAGE.md, "No -0"), so its `%`'s -0 is 0,
// and the port is held to its checked build (integer-floor.checked.out).
function floor_sum(from     , to     , by     )         {
  let s         = 0;
  for (let i      = from; i < to; ++i) s = s + math_floor(to_number(i - 50) / to_number(by));
  return s;
}
let down         = 0;
for (let i      = 0; i < 41; ++i) down = down + math_floor(to_number(i - 20) / 3);
print_line(`${down} ${floor_sum(0, 50, 4)} ${floor_sum(40, 60, 7)} ${floor_sum(50, 100, 1)}`);
let exact         = 0;
for (let i      = 0; i < 25; i += 4) exact = exact + math_floor(to_number(i - 12) / 4);
print_line(`${exact}`);
let odd         = 0;
for (let i      = 0; i < 9; ++i) odd = odd + math_floor(to_number(i - 4) / 2) * 10 + math_floor(to_number(i - 4) / 9);
print_line(`${odd}`);
let big         = 0;
for (let i      = 0; i < 3; ++i) big = big + math_floor((9007199254740000 - to_number(i)) / 1000);
print_line(`${big}`);
let wide         = 0;
for (let i      = 0; i < 3; ++i) wide = wide + math_floor((to_number(i) - 9007199254740000) / 1000);
print_line(`${wide}`);
let by         = 0;
for (let i      = 0; i < 7; ++i) by = by + math_floor(17 / to_number(i + 1));
print_line(`${by}`);
for (let d      = 0; d < 5; ++d) {
  print_line(`${d - 2} ${math_floor(5 / to_number(d - 2))} ${math_floor((0 - 5) / to_number(d - 2))} ${math_floor(0 / to_number(d - 2))}`);
}
for (let i      = 0; i < 13; i += 3) {
  const n      = i - 6;
  print_line(`${n} ${n % 3} ${n % 4} ${n % (0 - 4)} ${math_floor(to_number(n) / 2)} ${math_floor(to_number(n) / 1)}`);
}
let rem      = 0;
for (let i      = 0; i < 30; ++i) rem = rem + (i % 7);
print_line(`${rem} ${math_floor(-7 / 2)} ${math_floor(7 / -2)} ${math_floor(-0 / 5)}`);
